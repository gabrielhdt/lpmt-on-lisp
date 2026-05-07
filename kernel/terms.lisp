(defpackage :kernel
  (:use :cl :utilities)
  (:nicknames :ker)
  (:export
   :term :term-p
   :abst :make-abst :abst-p :abst-body
   :appl :make-appl :appl-p :appl-head :appl-tail
   :vari-p
   :substit
   :shift
   :get-args
   :add-args
   :signature :signature-p
   :whnf :snf))

(in-package :kernel)

(defstruct (abst (:constructor make-abst (body)))
  "Abstraction"
  (body 0 :type term))

(defstruct (appl (:constructor make-appl (head tail)))
  (head 0 :type term)
  (tail 0 :type term))

(defun vari-p (thing) (and (integerp thing) (>= thing 0)))

(defun term-p (thing)
  (or (appl-p thing) (abst-p thing) (vari-p thing) (symbolp thing)))
(deftype term ()
  '(satisfies term-p))

(defun shift (d m &optional (c 0))
  "D-place shift of term M above cutoff C."
  (cond
    ((vari-p m) (if (< m c) m (+ m d)))
    ((abst-p m) (make-abst (shift d (abst-body m) (1+ c))))
    ((appl-p m)
     (make-appl (shift d (appl-head m) c) (shift d (appl-tail m) c)))
    ((symbolp m) m)))

(declaim (ftype (function (integer term term) term) substit))
(defun substit (v s m)
  "Substitution [s/v]m."
  (cond
    ((vari-p m) (if (= v m) s m))
    ((abst-p m) (make-abst (substit (1+ v) (shift 1 s) (abst-body m))))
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

;; REVIEW: cut file here

(defun signature-p (thing)
  (and (listp thing)
       (every #'(lambda (e) (and (consp e) (symbolp (car e)) (term-p (cdr e))))
              thing)))
(deftype signature () '(satisfies signature-p))

(declaim (ftype (function (signature term) term) whnf))
(defun whnf (sig m)
  (labels
      ((self (m stk)
         (acond
          ((appl-p m) (self (appl-head m) (cons (appl-tail m) stk)))
          ((and (abst-p m) (consp stk))
           (self
            (shift -1 (substit 0 (shift 1 (car stk)) (abst-body m)))
            (cdr stk)))
          ((and (symbolp m) (assoc m sig)) (self (cdr it) stk))
          (t (add-args m stk)))))
    (self m nil)))

(declaim (ftype (function (signature term) term) snf))
(defun snf (sig m)
  (let ((wm (whnf sig m)))
    (cond
      ((vari-p wm) wm)
      ((appl-p wm) (make-appl (snf sig (appl-head wm)) (snf sig (appl-tail wm))))
      ((abst-p wm) (make-abst (snf sig (abst-body wm))))
      ((symbolp wm) wm))))
