(in-package :lpmt-on-lisp)

(defparameter *signature* (sig:make-signature 'default)
  "A default global signature holding decarations.")

(defun reset ()
  "Reset the signature to its initial state."
  (setf *signature* (sig:make-signature 'default)))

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

(defmacro defaxiom (sym pty &optional (sig *signature*))
  "Define symbol SYM as a new axiom of type PTY in signature SIG (or
`*signature*' if not given)."
  (let ((ty (gensym))
        (dty (scope pty)))
    `(let ((,ty (infer ,sig nil ,dty)))
       (if (or (boxp ,ty) (starp ,ty))
           (sig:add-name ,sig ',sym ,dty)))))

(defmacro defaxiom!  (sym pty &optional (sig '*signature*))
  "Same as `defaxiom' but updates SIG imperatively."
  `(setf ,sig (defaxiom ,sym ,pty ,sig)))

(defmacro defsym (sym pte &optional pty (sig '*signature*))
  "Declare symbol SYM as term PTE of type PTY in signature SIG (or `*signature*'
if not given). If the type PTY is not given, it is inferred."
  (let ((te (scope pte))
        (ty (if pty (scope pty))))
    `(if ,ty
         (progn
          (typecheck ,sig nil ,te ,ty)
          (sig:add-name ,sig ',sym ,ty ,te))
         (if-let (ty (infer ,sig nil ,te))
           (if (infer-sort ,sig nil ty)
               (sig:add-name ,sig ',sym ty ,te))))))

(defmacro defsym! (sym pte &optional pty (sig '*signature*))
  "Same as `defsym' but updates SIG imperatively."
  `(setf ,sig (defsym ,sym ,pte ,pty ,sig)))

(defmacro defrule (plhs prhs &optional (sig '*signature*))
  "Declare a new rewite rule with left-hand side PLHS and right-hand side PRHS
in signature SIG (or `*signature*' if not given)."
  (let* ((lhs (scope plhs))
         (rhs (scope prhs)))
    `(sig:add-rule ,sig ,lhs ,rhs)))

(defmacro defrule! (plhs prhs &optional (sig '*signature*))
  "Same as `defrule' but updates SIG imperatively."
  `(setf ,sig (defrule ,plhs ,prhs ,sig)))

(defmacro defrules ((&optional (sig '*signature*)) &body rules)
  "Define a bunch of rules RULES in signature SIG (defaults to `*signature*'.
Rules are added sequentially to the signature."
  (if (null rules)
      sig
      (let ((r1 (car rules))
            (sig* (gensym)))
        `(let ((,sig* (defrule ,(car r1) ,(cadr r1) ,sig)))
           (defrules (,sig*) ,(cdr rules))))))

(defmacro defrules! ((&optional (sig '*signature*)) &body rules)
  "Define a bunch of rules RULES in signature SIG (defaults to `*signature*'."
  `(progn
     ,@(mapcar (lambda (r) `(defrule! ,(car r) ,(cadr r) ,sig)) rules)))
