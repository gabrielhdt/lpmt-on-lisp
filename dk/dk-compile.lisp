(in-package :lpmt-on-lisp.dk)

(defgeneric compile (sign command))

(defmethod compile (sign (cmds list))
  (if (null cmds)
      sign
      (compile (compile sign (car cmds)) (cdr cmds))))

(defmethod compile (sign (decl dk-ast:declaration))
  (let ((ty (dk-ast:declaration-type decl)))
    (lpmt-on-lisp.typing:infer-sort sign '() ty)
    (lpmt-on-lisp.signature:add-name sign (dk-ast:declaration-name decl) ty)))

(defmethod compile (sign (defn dk-ast:definition))
  (let ((ty (if (dk-ast:definition-type defn)
                 (progn 
                   (lpmt-on-lisp.typing:typecheck
                    sign '()
                    (dk-ast:definition-term defn)
                    (dk-ast:definition-type defn))
                   (dk-ast:definition-type defn))
                 (lpmt-on-lisp.typing:infer sign '() (dk-ast:definition-term defn)))))
    (lpmt-on-lisp.signature:add-name
     sign
     (dk-ast:definition-name defn)
     ty
     (dk-ast:definition-term defn))))
