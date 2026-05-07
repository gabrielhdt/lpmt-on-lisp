(in-package :kernel)
(export '(whnf snf))

(declaim (optimize (speed 0) (space 0) (debug 3)))

(defun match-reduce (args rules)
  "Match arguments ARGS against rewrite rules RULES. It returns the result of
the reduction along with the arguments that have not been matched, if any."
  (if (null rules)
      (values nil nil)
      (with-slots (lhs rhs vars) (car rules)
        (aif (match* lhs args)
             (multiple-value-bind (b stk) it
               (let ((vars (mapcar (lambda (v) (binding v b)) vars)))
                 (values (apply rhs vars) stk)))
             (match-reduce args (cdr rules))))))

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
          ((symbolp m)
           ;; Can't use the `it' with the multiple values
           (multiple-value-bind (type defn rules) (find-sig sig m)
             (declare (ignore type))
             (cond
               (defn (self defn stk))
               (rules
                (multiple-value-bind (red stk) (match-reduce stk rules)
                  (self red stk)))
               (t (add-args m stk)))))
          (t (add-args m stk)))))
    (self m nil)))

(declaim (ftype (function (signature term) term) snf))
(defun snf (sig m)
  (let ((wm (whnf sig m)))
    (cond
      ((box-p wm) wm)
      ((star-p wm) wm)
      ((vari-p wm) wm)
      ((prod-p wm) (make-prod (snf sig (prod-domain wm))
                              (snf sig (prod-range wm))))
      ((abst-p wm) (make-abst (snf sig (abst-domain wm))
                              (snf sig (abst-body wm))))
      ((appl-p wm) (make-appl (snf sig (appl-head wm))
                              (snf sig (appl-tail wm))))
      ((symbolp wm) wm))))
