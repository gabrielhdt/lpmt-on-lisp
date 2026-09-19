(in-package :lpmt-on-lisp.dk)

(defstruct env bound rw-ctx signature)

(defun bind (env var)
  (make-env :bound (cons var (env-bound env))
            :rw-ctx (env-rw-ctx env)
            :signature (env-signature env)))

(defgeneric scope (env term))

(defmethod scope (env (ty dk-type))
  (declare (ignore env ty))
  lpmt-on-lisp.terms:+star+)

(defmethod scope (env (sym dk-name))
  (if-let ((idx (position (dk-name-name sym) (env-bound env))))
    (lpmt-on-lisp.terms:make-vari idx)
    (if-let ((idx (member (dk-name-name sym) (env-rw-ctx env))))
      (lpmt-on-lisp.terms:make-pvar (intern (dk-name-name sym)))
      (lpmt-on-lisp.terms:make-name (dk-name-name sym)))))

(defmethod scope (env (te dk-wrapped))
  (scope env (dk-wrapped-term te)))

(defmethod scope (env (te dk-arrow))
  (lpmt-on-lisp.terms:make-prod "_"
                                (scope env (dk-arrow-domain te))
                                (scope env (dk-arrow-range te))))

(defmethod scope (env (te dk-dep-arrow))
  (lpmt-on-lisp.terms:make-prod (dk-dep-arrow-var te)
                                (scope env (dk-dep-arrow-domain te))
                                (scope (bind env (dk-dep-arrow-var te))
                                       (dk-dep-arrow-range te))))

(defmethod scope (env (te dk-lambda))
  (lpmt-on-lisp.terms:make-abst (dk-lambda-var te)
                                (scope env (dk-lambda-domain te))
                                (scope (bind env (dk-lambda-var te))
                                       (dk-lambda-body te))))

(defmethod scope (env (te dk-lambda*))
  (lpmt-on-lisp.terms:make-abst (dk-lambda*-var te)
                                nil
                                (scope (bind env (dk-lambda*-var te))
                                       (dk-lambda*-body te))))

(defmethod scope (env (te dk-joker))
  (declare (ignore env te))
  (lpmt-on-lisp.terms:make-pvar))

(defmethod scope (env (te dk-appl))
  (lpmt-on-lisp.terms:make-appl (scope env (dk-appl-head te))
                                (scope env (dk-appl-operand te))))

(defmethod scope (env (decl dk-declaration))
  (setf (env-signature env)
        (lpmt-on-lisp.signature:add-name
         (env-signature env)
         (dk-declaration-name decl)
         (scope env (dk-declaration-type decl))))
  env)

(defmethod scope (env (defn dk-definition))
  (setf (env-signature env)
        (lpmt-on-lisp.signature.add-name
         (env-signature env)
         (dk-declaration-name decl)
         (scope env (dk-definition-type decl))
         (scope env (dk-definition-term decl)))))

(defmethod scope (env (rwr dk-rewrite-rule))
  (setf (env-rw-ctx env) (dk-rewrite-rule-context rwr))
  (setf (env-signature env)
        (lpmt-on-lisp.signature:add-rule
         (env-signature env)
         (scope env (dk-rewrite-rule-lhs rwr))
         (scope env (dk-rewrite-rule-rhs rwr)))))

(defmethod scope (env (cmds list))
  (if (null cmds)
      env
      (let ((cmd (car cmds)))
        (check-type cmd command)
        (scope (scope env cmd)
               (cdr cmds)))))
