(in-package :commands)

(defparameter *signature* nil
  "A default global signature holding decarations.")

(defmacro defaxiom (sym pty &optional (sig *signature*))
  "Define symbol SYM as a new axiom of type PTY in signature SIG (or
`*signature*' if not given)."
  (let ((ty (gensym))
        (dty (scope pty)))
    `(let ((,ty (infer ,sig nil ,dty)))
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
    `(if (and ,ty (typecheck ,sig nil ,te ,ty))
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
