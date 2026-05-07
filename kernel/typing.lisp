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

(declaim (ftype (function (signature context term) term) infer))
(defun infer (sig ctx te)
  "Infer the type of term TE in context CTX with symbols of signature SIG.
Either it returns the inferred type of TE or it raises a condition of type
`typing-error'."
  (cond
    ((box-p te) (error 'box-not-typable :context ctx))
    ((star-p te) :box)
    ((vari-p te) (nth te ctx))
    ((symbolp te) (multiple-value-bind (typ defn rules) (find-sig sig te)
                    (declare (ignore defn rules))
                    typ))
    ((abst-p te)
     (let ((domain (abst-domain te)) (body (abst-body te)))
       (make-prod domain (infer sig (cons domain ctx) body))))
    ((appl-p te)
     (let ((head (appl-head te)) (tail (appl-tail te)))
      (let ((hd-dom (infer sig ctx head)))
        (if (prod-p hd-dom)
            (if (typecheck sig ctx tail (prod-domain hd-dom))
                (shift -1 (substit 0 (shift 1 tail) (prod-range hd-dom)))
                (error 'not-convertible :context ctx
                                        :expected (prod-domain hd-dom)
                                        :got (infer sig ctx tail)))
            (error 'prod-expected :context ctx :got hd-dom :from head)))))
    ((prod-p te)
     (let ((domain (prod-domain te)) (range (prod-range te)))
       (and (typecheck sig ctx domain :star)
            (infer-sort sig (cons domain ctx) range))))))

(declaim (ftype (function (signature term term) boolean) convertible-p))
(defun convertible-p (sig te1 te2)
  (or (eq te1 te2) (equalp te1 te2) (equalp (snf sig te1) (snf sig te2))))

(declaim (ftype (function (signature context term term) boolean) typecheck))
(defun typecheck (sig ctx te ty)
  (let ((te-ty (infer sig ctx te)))
    (convertible-p sig te-ty ty)))

(declaim (ftype (function (signature context term) term) infer-sort))
(defun infer-sort (sig ctx te)
  (let ((ty (infer sig ctx te)))
    (if (or (star-p ty) (box-p ty))
        ty
        (error 'sort-expected :context ctx :got ty :from te))))
