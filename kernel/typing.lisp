(in-package :typing)

(declaim (optimize (speed 0) (space 0) (debug 3)))

(defun context-p (thing)
  (when (listp thing)
    (every #'term-p thing)))

(deftype context ()
  (and 'list '(satisfies context-p)))

;; Conditions and error management

(define-condition typing-error (error)
  ((context :initarg :context :accessor typing-error-context))
  (:documentation "The top class for errors raised during typing. The slot
CONTEXT contains the context in which the error is raised."))
(define-condition box-not-typable (typing-error) ()
  (:documentation "Raised when trying to type the top sort box."))
(define-condition sort-expected (typing-error)
  ((got :initarg :got :accessor sort-expected-got :type term)
   (from :initarg :from :accessor sort-expected-from :type term))
  (:documentation "Raised when the term FROM should be typed by a sort but have
type GOT instead."))
(define-condition not-convertible (typing-error)
  ((expected :initarg :expected
             :accessor not-convertible-expected
             :type term)
   (got :initarg :got
        :accessor not-convertible-got
        :type term))
  (:documentation "Raised when we obtain type GOT when type EXPECTED was
expected."))
(define-condition prod-expected (typing-error)
  ((got :initarg :got :accessor prod-expected-got :type term)
   (from :initarg :from :accessor prod-expected-from :type term))
  (:documentation "Raised when symbol FROM does not have a product type but
type GOT."))

(defgeneric infer (sig ctx te)
  (:documentation "Infer the type of term TE in context CTX with symbols of
signature SIG.  Either it returns the inferred type of TE or it raises a
condition of type `typing-error'."))

(defmethod infer (sig ctx (te (eql :box)))
  (declare (ignore sig))
  (error 'box-not-typable :context ctx))

(defmethod infer (sig ctx (te (eql :star)))
  (declare (ignore sig ctx te))
  :box)

(defmethod infer (sig ctx (te integer))
  (declare (ignore sig))
  (nth te ctx))

(defmethod infer (sig ctx (te symbol))
  (multiple-value-bind (typ defn rules) (find-sig sig te)
    (declare (ignore defn rules))
    typ))

(defmethod infer (sig ctx (te abst))
  (let ((domain (abst-domain te)) (body (abst-body te)))
    (make-prod domain (infer sig (cons domain ctx) body))))

(defmethod infer (sig ctx (te prod))
  (let ((domain (prod-domain te)) (range (prod-range te)))
    (and (typecheck sig ctx domain :star)
         (infer-sort sig (cons domain ctx) range))))

(defmethod infer (sig ctx (te appl))
  (let ((head (appl-head te)) (tail (appl-tail te)))
    (let ((hd-dom (infer sig ctx head)))
      (if (prod-p hd-dom)
          (progn
            (typecheck sig ctx tail (prod-domain hd-dom))
            (shift -1 (substit 0 (shift 1 tail) (prod-range hd-dom))))
          (error 'prod-expected :context ctx :got hd-dom :from head)))))

(declaim (ftype (function (signature term term) boolean) convertible-p))
(defun convertible-p (sig te1 te2)
  (or (eq te1 te2) (equalp te1 te2) (equalp (snf sig te1) (snf sig te2))))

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

(declaim (ftype (function (signature context term) term) infer-sort))
(defun infer-sort (sig ctx te)
  "Ensure that the type of term TE in signature SIG and context CTX is a sort."
  (let ((ty (infer sig ctx te)))
    (if (sortp ty)
        ty
        (error 'sort-expected :context ctx :got ty :from te))))
