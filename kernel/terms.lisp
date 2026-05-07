(in-package :terms)

;; The type of kinds. Sometimes called Kind.
(defun box-p (thing) (eql :box thing))

;; The type of types. Sometimes called Type.
(defun star-p (thing) (eql :star thing))

(defun sortp (thing)
  "True iff THING is a sort."
  (or (star-p thing) (box-p thing)))

(defstruct (prod (:constructor make-prod (domain range)))
  "Dependent (or not) product, also noted (Πx: D, R) or ((x: D) → R)."
  (domain :star :type term)
  (range 0 :type term))

(defstruct (abst (:constructor make-abst (domain body)))
  "Abstraction (λx: D, B)"
  (domain :star :type term)
  (body 0 :type term))

(defstruct (appl (:constructor make-appl* (head tail)))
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

(defgeneric shift (d m &optional c)
  (:documentation "D-place shift of term M above cutoff C."))
(defmethod shift (d (m (eql :box)) &optional c)
  (declare (ignore d m c))
  :box)
(defmethod shift (d (m (eql :star)) &optional c)
  (declare (ignore d m c))
  :star)
(defmethod shift (d (m symbol) &optional c)
  (declare (ignore d c))
  m)
(defmethod shift ((d integer) (m integer) &optional (c 0))
  (if (< m c) m (+ m d)))
(defmethod shift (d (m prod) &optional (c 0))
  (make-prod (shift d (prod-domain m) c)
             (shift d (prod-range m) (1+ c))))
(defmethod shift (d (m abst) &optional (c 0))
  (make-abst (shift d (abst-domain m) c)
             (shift d (abst-body m) (1+ c))))
(defmethod shift (d (m appl) &optional (c 0))
  (make-appl (shift d (appl-head m) c) (shift d (appl-tail m) c)))

(defgeneric substit (v s m)
  (:documentation "Substitution of variable V by term S in term M, sometimes
noted m[s/v]."))
(defmethod substit (v s (m (eql :box)))
  (declare (ignore v s m))
  :box)
(defmethod substit (v s (m (eql :star)))
  (declare (ignore v s m))
  :star)
(defmethod substit (v s (m symbol))
  (declare (ignore v s))
  m)
(defmethod substit ((v integer) s (m integer))
  (if (= v m) s m))
(defmethod substit (v s (m prod))
  (make-prod (substit v s (prod-domain m))
             (substit (1+ v) (shift 1 s) (prod-range m))))
(defmethod substit (v s (m abst))
  (make-abst (substit v s (abst-domain m))
             (substit (1+ v) (shift 1 s) (abst-body m))))
(defmethod substit (v s (m appl))
  (make-appl (substit v s (appl-head m))
             (substit v s (appl-tail m))))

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
