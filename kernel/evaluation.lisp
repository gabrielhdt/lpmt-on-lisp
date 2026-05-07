(in-package :evaluation)

(declaim (optimize (speed 0) (space 0) (debug 3)))

(defun match-reduce (args rules)
  "Match arguments ARGS against rewrite rules RULES. It returns the result of
the reduction along with the arguments that have not been matched, if any."
  (if (null rules)
      (values nil nil)
      (let ((lhs (rule-lhs (car rules)))
            (rhs (rule-rhs (car rules)))
            (vars (rule-vars (car rules))))
        (multiple-value-bind (b stk win) (match* lhs args)
          (if win
              (let ((vars (mapcar (lambda (v) (binding v b)) vars)))
                (values (apply rhs vars) stk))
              (match-reduce args (cdr rules)))))))

(defgeneric whnf (sig m &optional stk)
  (:documentation "Weak head normal form of term M applied to stack STK in
signature SIG."))

(defmethod whnf (sig (m appl) &optional stk)
  (destructuring-appl (op args) m
    (whnf sig op (append args stk))))
(defmethod whnf (sig (m abst) &optional stk)
  (if (endp stk)
      (call-next-method)
      (whnf sig
            (shift -1 (substit 0 (shift 1 (car stk)) (abst-body m)))
            (cdr stk))))
(defmethod whnf (sig (m symbol) &optional stk)
  (multiple-value-bind (type defn rules) (find-sig sig m)
    (declare (ignore type))
    (cond
      (defn (whnf sig defn stk))
      (rules
       ;; TODO: reduce only arguments that are matched (hence delay reduction of
       ;; arguments to the matching phase)
       (let ((stk (mapcar (lambda (a) (whnf sig a)) stk)))
         (multiple-value-bind (red rstk) (match-reduce stk rules)
           (if red (whnf sig red rstk) (make-appl m stk)))))
      (t (call-next-method)))))
(defmethod whnf (sig m &optional stk)
  (make-appl m stk))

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
      ((appl-p wm)
       (destructuring-appl (op args) wm
         (make-appl (snf sig op) (mapcar (lambda (e) (snf sig e)) args))))
      ((symbolp wm) wm))))
