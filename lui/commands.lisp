(in-package :commands)

(defparameter *signature* nil
  "A default global signature holding decarations.")

(defmacro with-handle-typing-errors (&body body)
  "Execute BODY handling the errors that may come from typing."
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

(defun infer* (sig ctx te)
  "Like infer, but with error management."
  (with-handle-typing-errors (infer sig ctx te)))
(defun typecheck* (sig ctx te ty)
  "Like typecheck, but with error management."
  (with-handle-typing-errors (typecheck sig ctx te ty)))

(defmacro defaxiom (sym pty &optional (sig *signature*))
  "Define symbol SYM as a new axiom of type PTY in signature SIG (or
`*signature*' if not given)."
  (let ((ty (gensym))
        (dty (scope pty)))
    `(let ((,ty (infer* ,sig nil ,dty)))
       (if (or (box-p ,ty) (star-p ,ty))
           (add-sig ,sig ',sym ,dty)))))

(defmacro defaxiom!  (sym pty &optional (sig '*signature*))
  "Same as `defaxiom' but updates SIG imperatively."
  `(setf ,sig (defaxiom ,sym ,pty ,sig)))

(defmacro defsym (sym pte &optional pty (sig '*signature*))
  "Declare symbol SYM as term PTE of type PTY in signature SIG (or `*signature*'
if not given). If the type PTY is not given, it is inferred."
  (let ((te (scope pte))
        (ty (if pty (scope pty))))
    `(if (and ,ty (typecheck* ,sig nil ,te ,ty))
         (add-sig ,sig ',sym ,ty ,te)
         (aif (infer ,sig nil ,te)
              (if (or (box-p it) (star-p it))
                  (add-sig ,sig ',sym it ,te))))))

(defmacro defsym! (sym pte &optional pty (sig '*signature*))
  "Same as `defsym' but updates SIG imperatively."
  `(setf ,sig (defsym ,sym ,pte ,pty ,sig)))

(defmacro defrule (plhs prhs &optional (sig '*signature*))
  "Declare a new rewite rule with left-hand side PLHS and right-hand side PRHS
in signature SIG (or `*signature*' if not given)."
  (let ((lhs (scope plhs :lhs))
        (rhs (scope prhs :rhs))
        (vars (sort (vars-in plhs) #'var<=)))
    `(add-rule ,sig ,lhs (lambda ,vars ,rhs) ',vars)))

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
