(in-package :lpmt-on-lisp.typing)

(declaim (optimize (speed 0) (space 0) (debug 3)))

(defun contextp (thing)
  (when (listp thing)
    (every #'termp thing)))

(deftype context ()
  (and 'list '(satisfies contextp)))

(defun pprint-context (ctx &optional (stream *standard-output*))
  (pprint-logical-block (stream ctx)
    (let ((k (- (length ctx) 1)))
      (dolist (ty (reverse ctx))
        (princ k stream)
        (princ ": " stream)
        (decf k)
        (princ ty stream)
        (fresh-line stream))))
  ;; There's a shift missing
  (princ "————————————————" stream)
  (fresh-line stream))

;; Conditions and error management

(define-condition typing-error (error)
  ((context :initarg :context :accessor typing-error-context))
  (:documentation "The top class for errors raised during typing. The slot
CONTEXT contains the context in which the error is raised."))

(define-condition box-not-typable (typing-error) ()
  (:documentation "Raised when trying to type the top sort box."))

(define-condition sort-expected (typing-error)
  ((got :initarg :got :reader sort-expected-got :type term)
   (from :initarg :from :reader sort-expected-from :type term))
  (:report (lambda (condition stream)
             (pprint-context (typing-error-context condition) stream)
             (format stream
                     "Expected ~a to be a type or a kind but its type is ~a."
                     (sort-expected-from condition)
                     (sort-expected-got condition))))
  (:documentation "Raised when the term FROM should be typed by a sort but have
type GOT instead."))

(define-condition not-convertible (typing-error)
  ((expected :initarg :expected
             :reader not-convertible-expected
             :type term)
   (got :initarg :got
        :reader not-convertible-got
        :type term))
  (:report (lambda (condition stream)
             (pprint-context (typing-error-context condition) stream)
             (format stream
                     "Expected ~a but got ~a."
                     (not-convertible-expected condition)
                     (not-convertible-got condition))))
  (:documentation "Raised when we obtain type GOT when type EXPECTED was
expected."))

(define-condition prod-expected (typing-error)
  ((got :initarg :got :reader prod-expected-got :type term)
   (from :initarg :from :reader prod-expected-from :type term))
  (:report (lambda (condition stream)
             (pprint-context (typing-error-context condition) stream)
             (format stream
                     "Expected ~a to be a function but its type is ~a."
                     (prod-expected-from condition)
                     (prod-expected-got condition))))
  (:documentation "Raised when symbol FROM does not have a product type but
type GOT."))

(defun ensure-product (sig te)
  "Ensure the given term TE is a product, reducing it (only) if necessary. It
returns NIL if TE is really not a product."
  (if (prodp te)
      te
      (let ((reduced (whnf sig te)))
        (when (prodp reduced)
          reduced))))

(defgeneric infer (sig ctx te)
  (:documentation "Infer the type of term TE in context CTX with symbols of
signature SIG.  Either it returns the inferred type of TE or it raises a
condition of type `typing-error'."))

(defmethod infer (sig ctx (te (eql +box+)))
  (declare (ignore sig))
  (error 'box-not-typable :context ctx))

(defmethod infer (sig ctx (te (eql +star+)))
  (declare (ignore sig ctx te))
  +box+)

(defmethod infer (sig ctx (te vari))
  (declare (ignore sig))
  ;; We need to shift the type as well because the variables that are in the
  ;; type are indexed relatively to the context the type is declared in.
  ;; For instance, if one typechecks
  ;; (Set :*) (El: Set → :*) |- λs: Set, λx: El s, λP: (El s → El s). P x
  ;; then it is encoded as
  ;; (Set :*) (El: Set → :*) |- λ λ λ (0 1)
  ;; where 0 : El 1 → El 1 and 1 : El 0
  ;; Draw the typechecking tree and you'll understand
  (shift (1+ (index te)) (nth (index te) ctx)))

(defmethod infer (sig ctx (te funid))
  (sig:find-name sig te))

(defmethod infer (sig ctx (te abst))
  (with-accessors ((bound bound) (dom domain) (b body)) te
    (make-prod bound dom (infer sig (cons dom ctx) b))))

(defmethod infer (sig ctx (te prod))
  (with-accessors ((domain domain) (range body)) te
      (and (typecheck sig ctx domain +star+)
           (infer-sort sig (cons domain ctx) range))))

(defmethod infer (sig ctx (te appl))
  (let ((tail (tail te))
        (head-inferred (infer sig ctx (head te))))
    (if-let ((head-ty-forced (ensure-product sig head-inferred)))
      (progn
        (typecheck sig ctx tail (domain head-ty-forced))
        (shift -1 (substit (make-vari 0) (shift 1 tail) (body head-ty-forced))))
      (error 'prod-expected :context ctx :got head-ty-forced :from (head te)))))

(declaim (ftype (function (signature term term) *) convertible-p))
(defun convertible-p (sig te1 te2)
  (or (eq te1 te2)                      ;pointer equality
      (eqs te1 te2)                     ;syntactic equality
      (eqs (snf sig te1) (snf sig te2))))

;; REVIEW should the specification be "fail if it does not typecheck", or
;; "evaluates to true if it typechecks, and fail otherwise"?
(declaim (ftype (function (signature context term term) *) typecheck))
(defun typecheck (sig ctx te ty)
  "Ensure that term TE has type TY in context CTX and signature SIG.
It is true if it is the case, and it fails with `not-convertible' otherwise.

It is safer to check that `typecheck' doesn't fail rather than check that it
returns something true."
  (let ((te-ty (infer sig ctx te)))
    (or (convertible-p sig te-ty ty)
        (error 'not-convertible :context ctx :expected ty :got te-ty))))

(declaim (ftype (function (signature context term) sort$) infer-sort))
(defun infer-sort (sig ctx te)
  "Ensure that the type of term TE in signature SIG and context CTX is a sort."
  (let ((ty (infer sig ctx te)))
    (if (sortp ty)
        ty
        (error 'sort-expected :context ctx :got ty :from te))))
