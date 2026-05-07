(defpackage :commands
  (:use :cl :utilities :kernel)
  (:nicknames :cmd)
  (:export
   :scope
   :*signature*
   :defaxiom :defaxiom!
   :defsym :defsym!
   :defrule :defrule!))

(in-package :commands)

(defparameter *signature* nil
  "A default global signature holding decarations.")

(defmacro defaxiom (sym pty &optional (sig *signature*))
  "Define symbol SYM as a new axiom of type PTY in signature SIG. Defaults to
`*signature*'"
  (let ((ty (gensym))
        (dty (scope:term pty)))
    `(let ((,ty (infer ,sig nil ,dty)))
       (if (or (box-p ,ty) (star-p ,ty))
           (add-sig ,sig ',sym ,dty)))))

(defmacro defaxiom!  (sym pty &optional (sig *signature*))
  `(setf ,sig (defaxiom ,sym ,pty ,sig)))

(defmacro defsym (sym pte &optional pty (sig *signature*))
  "Define symbol SYM as term PT in signature SIG. Defaults to `*signature*'."
  (let ((te (scope:term pte))
        (ty (if pty (scope:term pty))))
    `(if (and ,ty (typecheck ,sig nil ,te ,ty))
         (add-sig ,sig ',sym ,ty ,te)
         (aif (infer ,sig nil ,te)
              (if (or (box-p it) (star-p it))
                  (add-sig ,sig ',sym it ,te))))))

(defmacro defsym! (sym pte &optional pty (sig *signature*))
  `(setf ,sig  (defsym ,sym ,pte ,pty ,sig)))

(defmacro defrule (plhs prhs &optional (sig *signature*))
  (let ((lhs (scope:term plhs :lhs))
        (rhs (scope:term prhs :rhs))
        (vars (sort (vars-in plhs)
                    (lambda (s u) (string<= (symbol-name s)
                                            (symbol-name u))))))
    `(add-rule ,sig ,lhs (lambda ,vars ,rhs) ',vars)))

(defmacro defrule! (plhs prhs &optional (sig *signature*))
  `(setf ,sig (defrule ,plhs ,prhs ,sig)))
