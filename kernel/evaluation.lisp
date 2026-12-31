(in-package :lpmt-on-lisp.evaluation)

(declaim (optimize (speed 0) (space 0) (debug 3)))

(export '(match1 eq-modulo beta whnf snf))

;;; Matching

(defun wildcardp (thing)
  (and (pvarp thing) (null (id thing))))

(declaim (ftype
          (function (pattern term &optional (or null function))
                    (values rw-substit boolean &optional))
          match1))
(defun match1 (p x &optional red)
  "Match term X against pattern P and return the substitution binding pattern
variables of P to subterms of X. When RED is not NIL
X may be reduced using RED to make it match the pattern.

Non linearity is not handled by this function, the same pattern variables may be
bound several times in the returned substitution."
  (aif2 (match1* p x red)
        (values it t)
        (if red
            (match1* p (funcall red x) red)
            (values nil nil))))

(defun match1* (x y red)
  (acond2
   ((or (eqs x y) (wildcardp x)) (values '() t))
   ((pvarp x) (values (list (cons x y)) t))
   ((and (abstp x) (abstp y)) (match1 (body x) (body y) red))
   ((and (prodp x) (prodp y)) (match1 (body x) (body y) red))
   ((and (applp x) (applp y) (match1 (head x) (head y) red))
    (append (match1 (tail x) (tail y) red) it))
   (t (values nil nil))))

(declaim (ftype (function (list vari) (values list &optional)) bindings))
(defun bindings (subst x)
  "Return a list of all the `cdr' of the cells of SUBST whose `car' is X."
  (labels ((recbind (subst &optional binds)
             (if-let ((it (member-if (lambda (b)
                                       (eql x (car b)))
                                     subst)))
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

;; TODO pass the reduction as argument to MATCH-STK
(defun match-stk (sig rules stk)
  "Match STK against RULES."
  (unless (endp rules)
    (with-slots (lhs rhs) (car rules)
      (labels ((match* (lhs stk &optional binds)
                 (cond
                   ((endp lhs)
                    (values binds stk t))
                   ((and (consp lhs) (endp stk))
                    nil)
                   (t (aif2 (match1 (car lhs) (car stk) (curry #'whnf sig))
                            (match* (cdr lhs) (cdr stk) (append it binds)))))))
        (multiple-value-bind (substitution rstk win) (match* lhs stk)
          (if win
              (aif2 (non-linearity-solve sig substitution)
                    (values (apply-substit-rhs it rhs) rstk)
                    (values nil nil))
              (match-stk sig (cdr rules) stk)))))))

(declaim (ftype (function (abst pattern) pattern) beta))
(defun beta (abst by)
  "β reduction: (λ.t)v → [v/0]t where ABST is λ.t and BY is v."
  (shift -1 (substit (make-vari 0) (shift 1 by) (body abst))))

(defgeneric whnf (sig m &optional stk)
  (:documentation "Weak head normal form of term M applied to stack STK in
signature SIG."))

(defmethod whnf (sig (m appl) &optional stk)
  (multiple-value-bind (op args) (spine m)
    (whnf sig op (append args stk))))

(defmethod whnf (sig (m abst) &optional stk)
  (if (endp stk)
      (call-next-method)
      (whnf sig (beta m (car stk)) (cdr stk))))

(defmethod whnf (sig (f funid) &optional stk)
  (multiple-value-bind (type defn) (find-name sig f)
    (declare (ignore type))
    (acond
      (defn (whnf sig it stk))
      (t
       (let ((rules (sig:fetch-rules sig f)))
         (multiple-value-bind (reduct rem-stk) (match-stk sig rules stk)
           (if reduct
               (whnf sig reduct rem-stk)
               (call-next-method))))))))

(defmethod whnf (sig m &optional stk)
  (if (endp stk)
      m
      (make-appl m (car stk) (cdr stk))))

(defgeneric eq-modulo (sig x y)
  (:documentation "Assert whether X and Y are equal modulo rewrite rules in
signature SIG."))

(defmethod eq-modulo (sig x y)
  (or (eqs x y) (eqs (snf sig x) (snf sig y))))

(declaim (ftype (function (signature pattern) (values pattern &optional)) snf))
(defun snf (sig te)
  (snf* sig (whnf sig te)))

(defgeneric snf* (sig te))

(defmethod snf* (sig (te atomos))
  (declare (ignore sig))
  te)

(defmethod snf* (sig (te prod))
  (make-prod (bound te)
             (snf sig (domain te))
             (snf sig (body te))))

(defmethod snf* (sig (te abst))
  (make-abst (bound te)
             (snf sig (domain te))
             (snf sig (body te))))

(defmethod snf* (sig (te appl))
  (multiple-value-bind (op args) (spine te)
    (make-appl (snf sig op) (snf sig (car args))
               (mapcar (lambda (e) (snf sig e)) (cdr args)))))
