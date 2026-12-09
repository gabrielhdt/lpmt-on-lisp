(in-package :lpmt-on-lisp)

(defun reset ()
  "Reset the signature to its initial state."
  (setf (env-signature *env*) (sig:make-signature 'default)))

(defmacro with-handle-typing-errors (&body body)
  "Execute BODY but pretty prints typing errors."
  `(handler-bind
       ((box-not-typable (lambda (c)
                           (declare (ignore c))
                           (format *error-output* "Box is not typable")))
        (sort-expected
          (lambda (c)
            (format *error-output*
                    "Term \"~a\" was expected to be a sort ~
but it has type \"~a\""
                    (sort-expected-from c) (sort-expected-got c))))
        (not-convertible
          (lambda (c)
            (format *error-output*
                    "Terms are not convertible, exptected~% \"~a\" got~% \"~a\""
                    (not-convertible-expected c) (not-convertible-got c))))
        (prod-expected
          (lambda (c)
            (format *error-output*
                    "Term \"~a\" should have a product type ~
but it has type \"~a\""
                    (prod-expected-from c) (prod-expected-got c)))))
     ,@body))

(declaim (ftype (function (symbol (or atom list) env) env) declare-axiom))
(defun declare-axiom (sym pty env)
  "Define symbol SYM as a new axiom of type PTY in signature SIG (or
`*signature*' if not given)."
  (let* ((dty (parse env pty))
         (ty (infer (env-signature env) nil dty)))
    (if (or (boxp ty) (starp ty))
        (let ((f (env-register env sym)))
          (%make-env :signature (sig:add-fun (env-signature env) f dty)
                     :globals (env-globals env))))))

(defmacro decaxiom! (sym pty &optional (env '*env*))
  "Same as `decaxiom' but updates SIG imperatively."
  `(setf ,env (declare-axiom ',sym ',pty ,env)))

(defmacro decaxiom (sym pty &optional (env '*env*))
  `(declare-axiom ',sym ',pty ,env))

(defun define-symbol (sym pte &optional pty (env *env*))
  "Declare symbol SYM as term PTE of type PTY in signature SIG (or `*signature*'
if not given). If the type PTY is not given, it is inferred."
  (let ((te (parse env pte))
        (ty (when pty
              (parse env pty)))
        (f (make-funid (env-name env) sym)))
    (if ty
        (progn
          (typecheck (env-signature env) nil te ty)
          (%make-env :signature (sig:add-fun (env-signature env) f ty te)
                     :globals (env-globals env)))
        (if-let (ty (infer (env-signature env) nil te))
          (when (infer-sort (env-signature env) nil ty)
            (%make-env :signature (sig:add-fun (env-signature env) f ty te)
                       :globals (env-globals env)))))))

(defmacro defsym (sym pte &optional pty (env '*env*))
  `(define-symbol ',sym ',pte ',pty ,env))

(defmacro defsym! (sym pte &optional pty (env '*env*))
  "Same as `defsym' but updates SIG imperatively."
  `(setf ,env (define-symbol ',sym ',pte ',pty ,env)))

(defun declare-rule (plhs prhs &optional (env *env*))
  "Declare a new rewite rule with left-hand side PLHS and right-hand side PRHS
in signature SIG (or `*signature*' if not given)."
  (let* ((lhs (parse env plhs))
         (rhs (parse env prhs)))
    (%make-env :signature (sig:add-rule (env-signature env) lhs rhs)
               :globals (env-globals env))))

(defmacro decrule (plhs prhs &optional (env '*env))
  `(declare-rule ',plhs ',prhs ,env))

(defmacro decrule! (plhs prhs &optional (env '*env*))
  "Same as `defrule' but updates SIG imperatively."
  `(setf ,env (declare-rule ',plhs ',prhs ,env)))

(defmacro decrules ((&optional (env '*env*)) &body rules)
  "Define a bunch of rules RULES in signature SIG (defaults to `*signature*'.
Rules are added sequentially to the signature."
  (if (null rules)
      env
      (let ((r1 (car rules))
            (env* (gensym)))
        `(let ((,env* (decrule ,(car r1) ,(cadr r1) ,env)))
           (decrules (,env*) ,(cdr rules))))))

(defmacro decrules! ((&optional (env '*env*)) &body rules)
  "Define a bunch of rules RULES in signature SIG (defaults to `*signature*'."
  `(progn
     ,@(mapcar (lambda (r)
                 `(decrule! ,(car r) ,(cadr r) ,env))
               rules)))
