(in-package :lpmt-on-lisp.dk)

(defgeneric compile (sign command))

(defmethod compile (sign (cmds list))
  (if (null cmds)
      sign
      (compile (compile sign (car cmds)) (cdr cmds))))

(defmethod compile (sign (decl dk-ast:declaration))
  (let ((ty (dk-ast:declaration-type decl)))
    (lpmt-on-lisp.typing:infer-sort sign '() ty)
    (lpmt-on-lisp.signature:add-fun sign (dk-ast:declaration-name decl) ty)))

(defmethod compile (sign (defn dk-ast:definition))
  (let ((ty (if (dk-ast:definition-type defn)
                 (progn 
                   (lpmt-on-lisp.typing:typecheck
                    sign '()
                    (dk-ast:definition-term defn)
                    (dk-ast:definition-type defn))
                   (dk-ast:definition-type defn))
                 (lpmt-on-lisp.typing:infer sign '() (dk-ast:definition-term defn)))))
    (lpmt-on-lisp.signature:add-fun
     sign
     (dk-ast:definition-name defn)
     ty
     (dk-ast:definition-term defn))))

(defmethod compile (sign (rwr scoped-rewrite-rule))
  ;; SR checking should occur there
  (lpmt-on-lisp.signature:add-rule sign
                                   (scoped-rewrite-rule-lhs rwr)
                                   (scoped-rewrite-rule-rhs rwr)))

(defmethod compile (sign (e dk-ast:eval))
  (format *error-output* "~%~a" e)
  sign)

(defmethod compile (sign (e dk-ast:infer))
  (format *error-output* "~%~a" e)
  sign)

(defmethod compile (sign (e dk-ast:print))
  (format *error-output* "~%~a" e)
  sign)

(defmethod compile (sign (eq dk-ast:check-eq))
  (let ((eqm (lpmt-on-lisp.evaluation:eq-modulo
              sign
              (dk-ast:check-eq-left eq)
              (dk-ast:check-eq-right eq))))
    (when (and (not (dk-ast:check-eq-negative eq))
               (not eqm))
      (error "~%Assertion failed: ~a ≡ ~b"
             (dk-ast:check-eq-left eq)
             (dk-ast:check-eq-right eq)))
    (when (and (dk-ast:check-eq-negative eq) eqm)
      (error "~%Assertion failed: not (~a ≡ ~b)"
             (dk-ast:check-eq-left eq)
             (dk-ast:check-eq-right eq))))
  sign)

(defmethod compile (sign (cty dk-ast:check-type))
  (let* ((te (dk-ast:check-type-term cty))
         (ty (dk-ast:check-type-type cty))
         (opposite (dk-ast:check-type-negative cty))
         (oftyp (lpmt-on-lisp.typing:typecheck sign '() te ty)))
    (when (and (not opposite) (not oftyp))
      (error "~%Assertion failed: ~a: ~a" te ty))
    (when (and opposite oftyp)
      (error "~%Assertion failed: not (~a: ~a)" te ty)))
  sign)
