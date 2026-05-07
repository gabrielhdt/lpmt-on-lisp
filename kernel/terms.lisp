(defpackage :kernel
  (:use :cl :utilities)
  (:export
   :term :term-p
   :box :box-p :star :star-p
   :prod :make-prod :prod-p :prod-domain :prod-range
   :abst :make-abst :abst-p :abst-domain :abst-body
   :appl :make-appl :appl-p :appl-head :appl-tail
   :vari-p
   :substit
   :shift
   :get-args
   :add-args))

(in-package :kernel)

;; The type of kinds. Sometimes called Kind.
(intern "box")
(defun box-p (thing) (eql 'box thing))

;; The type of types. Sometimes called Type.
(intern "star")
(defun star-p (thing) (eql 'star thing))

(defstruct (prod (:constructor make-prod (domain range)))
  "Dependent (or not) product, also noted (Πx: D, R) or ((x: D) → R)."
  (domain 'star :type term)
  (range 0 :type term))

(defstruct (abst (:constructor make-abst (domain body)))
  "Abstraction (λx: D, B)"
  (domain 'star :type term)
  (body 0 :type term))

(defstruct (appl (:constructor make-appl (head tail)))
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

(declaim (ftype (function (term &optional list) *) get-args))
(defun get-args (m &optional args)
  (if (appl-p m)
      (get-args (appl-head m) (cons (appl-tail m) args))
      (values m args)))

(declaim (ftype (function (term list) term) add-args))
(defun add-args (m args)
  (reduce #'make-appl args :initial-value m))
