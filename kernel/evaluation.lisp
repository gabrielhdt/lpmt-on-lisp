(in-package :evaluation)

(declaim (optimize (speed 0) (space 0) (debug 3)))

(export '(match1 eq-modulo whnf snf))

;;; Matching

(defun wildcardp (thing)
  (and (pvarp thing) (null (id thing))))

(declaim (ftype
          (function (signature pattern term &optional rw-substit)
                    (values rw-substit boolean &optional))
          match1))
(defun match1 (sig p x &optional substit)
  "Match term X against pattern P and return the substitution binding pattern
variables of P to subterms of X. X may be reduced using rewrite rules in SIG.

Non linearity is not handled by this function, the same pattern variables may be
bound several times in the returned substitution."
  (aif2 (match1* sig p x substit)
        (values it t)
        (match1* sig p (whnf sig x) substit)))

(defun match1* (sig x y binds)
  (acond2
   ((or (eqs x y) (wildcardp x)) (values binds t))
   ((pvarp x) (values (acons x y binds) t))
   ((and (abstp x) (abstp y)) (match1 sig (body x) (body y) binds))
   ((and (prodp x) (prodp y)) (match1 sig (body x) (body y) binds))
   ((and (applp x) (applp y) (match1 sig (head x) (head y) binds))
    (match1 sig (tail x) (tail y) it))
   (t (values nil nil))))

(declaim (ftype (function (list vari) list) bindings))
(defun bindings (subst x)
  "Return a list of all the `cdr' of the cells of SUBST whose `car' is X."
  (labels ((recbind (subst &optional binds)
             (aif (member-if (lambda (b)
                               (eql x (car b)))
                             subst)
                  (recbind (cdr it) (cons (caar it) binds))
                  (recbind (cdr subst) binds))))
    (recbind subst)))

(defun non-linearity-solve (sig subst)
  "Assert that if a `pvar' P is bound more than once in SUBST, its bindings are
convertible. If so, return two values: a new substitution where bindings are
unique and `t' (to distinguish between an empty substitution and a failure).
Otherwise, `return `nil' and `nil'."
  (labels ((recnls (bindings &optional usubst)
             (acond
               ((null bindings) (values usubst t))
               ((assoc (caar bindings) usubst)
                (if (eq-modulo sig (cdr it) (cdar bindings))
                    (recnls (cdr bindings) usubst)
                    (values nil nil)))
               (t (recnls (cdr bindings) (cons (car bindings) usubst))))))
    (recnls subst)))

(defun match-stk (sig rules stk)
  "Match STK against RULES."
  (if (null rules)
      (values nil nil)
      (with-slots (lhs rhs) (car rules)
        (let* ((binds (mapcar (curry #'match1 sig) lhs stk))
               (binds (apply #'append binds)))
          (aif2 (non-linearity-solve sig binds)
                (values (apply-substit-rhs it rhs) (surplus lhs stk))
                (match-stk sig (cdr rules) stk))))))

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
            (shift -1 (substit (make-vari 0) (shift 1 (car stk)) (body m)))
            (cdr stk))))

(defmethod whnf (sig (m name) &optional stk)
  (multiple-value-bind (type defn) (find-name sig m)
    (declare (ignore type))
    (acond
      (defn (whnf sig it stk))
      (t
       (let ((rules (sig:fetch-rules sig m)))
         (multiple-value-bind (reduct rem-stk) (match-stk sig rules stk)
           (if reduct
               (whnf sig reduct rem-stk)
               (call-next-method))))))))

(defmethod whnf (sig m &optional stk)
  (make-appl m stk))

(defgeneric eq-modulo (sig x y)
  (:documentation "Assert whether X and Y are equal modulo rewrite rules in
signature SIG."))

(defmethod eq-modulo (sig x y)
  (or (eqs x y) (eqs (snf sig x) (snf sig y))))

(defgeneric snf (sig te))

(defmethod snf :around (sig te)
  (call-next-method sig (whnf (sig te))))

(defmethod snf (sig (te atom$))
  (declare (ignore sig))
  te)

(defmethod snf (sig (te prod))
  (make-prod (snf sig (domain te)) (snf sig (body te))))

(defmethod snf (sig (te abst))
  (make-abst (snf sig (domain te)) (snf sig (body te))))

(defmethod snf (sig (te appl))
  (destructuring-appl (op args) te
    (make-appl (snf sig op) (mapcar (lambda (e) (snf sig e)) args))))
