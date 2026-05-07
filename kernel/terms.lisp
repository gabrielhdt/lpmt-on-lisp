(defpackage :kernel
  (:use :cl)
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
   :whnf :snf
   :scope))

(in-package :kernel)

(defstruct (abst (:constructor make-abst (body)))
  "Abstraction"
  (body 0 :type term))

(defstruct (appl (:constructor make-appl (head tail)))
  (head 0 :type term)
  (tail 0 :type term))

(defun vari-p (thing) (and (integerp thing) (>= thing 0)))

(defun term-p (thing)
  (or (appl-p thing) (abst-p thing) (vari-p thing)))
(deftype term ()
  '(satisfies term-p))

(defun shift (d m &optional (c 0))
  "D-place shift of term M above cutoff C."
  (cond
    ((vari-p m) (if (< m c) m (+ m d)))
    ((abst-p m) (make-abst (shift d (abst-body m) (1+ c))))
    ((appl-p m)
     (make-appl (shift d (appl-head m) c) (shift d (appl-tail m) c)))))

(declaim (ftype (function (integer term term) term) substit))
(defun substit (v s m)
  "Substitution [s/v]m."
  (cond
    ((vari-p m) (if (= v m) s m))
    ((abst-p m) (make-abst (substit (1+ v) (shift 1 s) (abst-body m))))
    ((appl-p m) (make-appl (substit v s (appl-head m))
                           (substit v s (appl-tail m))))))

(declaim (ftype (function (term &optional list) *) get-args))
(defun get-args (m &optional args)
  (if (appl-p m)
      (get-args (appl-head m) (cons (appl-tail m) args))
      (values m args)))

(declaim (ftype (function (term list) term) add-args))
(defun add-args (m args)
  (reduce #'make-appl args :initial-value m))

(declaim (ftype (function (term &optional list) term) whnf))
(defun whnf (m &optional stk)
  (cond
    ((appl-p m) (whnf (appl-head m) (cons (appl-tail m) stk)))
    ((and (abst-p m) stk)
     (let ((reduct (shift -1 (substit 0 (shift 1 (car stk)) (abst-body m)))))
       (whnf reduct (cdr stk))))
    (t (add-args m stk))))

(declaim (ftype (function (term) term) snf))
(defun snf (m)
  (let ((wm (whnf m)))
    (cond
      ((vari-p wm) wm)
      ((appl-p wm) (make-appl (snf (appl-head wm)) (snf (appl-tail wm))))
      ((abst-p wm) (make-abst (snf (abst-body wm)))))))

;; TODO move out of kernel
(declaim (ftype (function (* &optional list) term) scope))
(defun scope (pt &optional ctx)
  (cond
    ((symbolp pt) (position pt ctx))
    ((and (listp pt) (and (symbolp (car pt))) (equalp (car pt) :->))
     (destructuring-bind (l id body) pt
       (declare (ignore l))
       (make-abst (scope body (cons id ctx)))))
    (t (add-args (scope (car pt) ctx)
                 (mapcar #'(lambda (e) (scope e ctx)) (cdr pt))))))
