(in-package :terms)

;; The type of kinds. Sometimes called Kind.
(defun box-p (thing) (eql :box thing))

;; The type of types. Sometimes called Type.
(defun star-p (thing) (eql :star thing))

(defstruct (prod (:constructor make-prod (domain range))
                 (:print-function (lambda (obj s d)
                                    (print-unreadable-object (obj s)
                                      (pp-term s obj d)))))
  "Dependent (or not) product, also noted (Πx: D, R) or ((x: D) → R)."
  (domain :star :type term)
  (range 0 :type term))

(defstruct (abst (:constructor make-abst (domain body))
                 (:print-function (lambda (obj s d)
                                    (print-unreadable-object (obj s)
                                      (pp-term s obj d)))))
  "Abstraction (λx: D, B)"
  (domain :star :type term)
  (body 0 :type term))

(defstruct (appl (:constructor make-appl* (head tail))
                 (:print-function (lambda (obj s d)
                                    (print-unreadable-object (obj s)
                                      (pp-term s obj d)))))
  (head 0 :type term)
  (tail 0 :type term))

(defun vari-p (thing) (and (integerp thing) (>= thing 0)))

(defun term-p (thing)
  (or (box-p thing) (star-p thing)
      (prod-p thing)
      (appl-p thing) (abst-p thing) (vari-p thing)
      (symbolp thing)))
(deftype term ()
  '(satisfies term-p))

(defgeneric pp-term (stream obj &optional colon-p at-sign-p)
  (:documentation "Prints object OBJ to STREAM, wrapping it between
parentheses if COLON-P is true."))
(defmethod pp-term (stream (te symbol) &optional colon-p at-sign-p)
  (declare (ignore colon-p at-sign-p))
  (princ te stream))
(defmethod pp-term (stream (te integer) &optional colon-p at-sign-p)
  (declare (ignore colon-p at-sign-p))
  (princ te stream))
(defmethod pp-term (stream (te prod) &optional colon-p at-sign-p)
  (declare (ignore colon-p at-sign-p))
  (format stream "(-> _ ~:/terms:pp-term/ ~:/terms:pp-term/)"
          (prod-domain te) (prod-range te)))
(defmethod pp-term (stream (te abst) &optional colon-p at-sign-p)
  (declare (ignore colon-p at-sign-p))
  (format stream "(=> _ ~:/terms:pp-term/ ~:/terms:pp-term/)"
          (abst-domain te) (abst-body te)))
(defmethod pp-term (stream (te appl) &optional colon-p at-sign-p)
  (declare (ignore at-sign-p))
  (if colon-p (princ "(" stream))
  (format stream "~/terms:pp-term/ ~:/terms:pp-term/"
          (appl-head te) (appl-tail te))
  (if colon-p (princ ")" stream)))

(defun shift (d m &optional (c 0))
  "D-place shift of term M above cutoff C."
  (cond
    ((box-p m) m)
    ((star-p m) m)
    ((vari-p m) (if (< m c) m (+ m d)))
    ((prod-p m)
     (make-prod (shift d (prod-domain m) c) (shift d (prod-range m) (1+ c))))
    ((abst-p m)
     (make-abst (shift d (abst-domain m) c) (shift d (abst-body m) (1+ c))))
    ((appl-p m)
     (make-appl (shift d (appl-head m) c) (shift d (appl-tail m) c)))
    ((symbolp m) m)))

(declaim (ftype (function (integer term term) term) substit))
(defun substit (v s m)
  "Substitution [s/v]m."
  (cond
    ((box-p m) m)
    ((star-p m) m)
    ((vari-p m) (if (= v m) s m))
    ((prod-p m) (make-prod (substit v s (prod-domain m))
                           (substit (1+ v) (shift 1 s) (prod-range m))))
    ((abst-p m) (make-abst (substit v s (abst-domain m))
                           (substit (1+ v) (shift 1 s) (abst-body m))))
    ((appl-p m) (make-appl (substit v s (appl-head m))
                           (substit v s (appl-tail m))))
    ((symbolp m) m)))

(declaim (ftype (function (term &optional list) (values term list)) appl-args))
(defun appl-args (m &optional args)
  "Break an application to return the operator and the arguments as a list.  For
instance, (appl-args (f a b c)) returns (values f '(a b c))"
  (if (appl-p m)
      (appl-args (appl-head m) (cons (appl-tail m) args))
      (values m args)))

(defmacro destructuring-appl ((op args) te &body body)
  `(multiple-value-bind (,op ,args) (appl-args ,te)
     ,@body))

(declaim (ftype (function (term (or list term)) term) make-appl))
(defun make-appl (m args)
  (if (listp args)
      (reduce #'make-appl* args :initial-value m)
      (make-appl* m args)))
