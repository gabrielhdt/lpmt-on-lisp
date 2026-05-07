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

(declaim (ftype (function (* &optional list) term) scope))
(defun scope (pt &optional vars)
  "Scope pre-term PT to a term with bound variables of VARS."
  (acond
   ((eql pt :box) (error "[box] cannot be used in the syntax."))
   ((or (eql pt :star) (eql pt :*)) 'star)
   ((and (symbolp pt) (position pt vars)) it) ;bound variable
   ((symbolp pt) pt)                          ;symbol of signature
   ((and (listp pt) (symbolp (car pt)) (equalp (symbol-name (car pt)) "->"))
    (destructuring-bind (l id domain range) pt
      (declare (ignore l))
      (make-prod (scope domain vars) (scope range (cons id vars)))))
   ((and (listp pt) (symbolp (car pt)) (equalp (symbol-name (car pt)) "=>"))
    (destructuring-bind (l id domain body) pt
      (declare (ignore l))
      (make-abst (scope domain vars) (scope body (cons id vars)))))
   (t (add-args (scope (car pt) vars)
                (mapcar #'(lambda (e) (scope e vars)) (cdr pt))))))

(defdelim #\[ #\] (&rest args)
  `(scope ',args))

;; Terms can be scoped using the read macro #[t]

(defparameter *signature* nil
  "A default global signature holding decarations.")

(defmacro defaxiom (sym pty &optional (sig *signature*))
  "Define symbol SYM as a new axiom of type PTY in signature SIG. Defaults to
`*signature*'"
  (let ((ty (gensym)) (dty (gensym)))
    `(let* ((,dty (scope ',pty))
            (,ty (infer ,sig nil ,dty)))
       (if (or (box-p ,ty) (star-p ,ty))
           (add-sig ,sig ',sym ,dty)))))

(defmacro defaxiom!  (sym pty &optional (sig *signature*))
  `(setf ,sig (defaxiom ,sym ,pty ,sig)))

(defmacro defsym (sym pte &optional pty (sig *signature*))
  "Define symbol SYM as term PT in signature SIG. Defaults to `*signature*'."
  (let ((te (gensym))
        (ty (gensym)))
    `(let ((,te (scope ',pte))
           (,ty (if ',pty (scope ',pty))))
       (if (and ,ty (typecheck ,sig nil ,te ,ty))
           (add-sig ,sig ',sym ,ty ,te)
           (aif (infer ,sig nil ,te)
                (if (or (box-p it) (star-p it))
                    (add-sig ,sig ',sym it ,te)))))))

(defmacro defsym! (sym pte &optional pty (sig *signature*))
  `(setf ,sig  (defsym ,sym ,pte ,pty ,sig)))

(defmacro defrule (plhs prhs &optional (sig *signature*))
  (let ((lhs (gensym))
        (rhs (gensym))
        (vars (sort (vars-in plhs)
                    (lambda (s u) (string<= (symbol-name s)
                                            (symbol-name u))))))
    `(let ((,lhs (scope ',plhs))
           (,rhs (lambda ,vars (scope ,prhs))))
       (add-rule ,sig ,lhs ,rhs ',vars))))

(defmacro defrule! (plhs prhs &optional (sig *signature*))
  `(setf ,sig (defrule ,plhs ,prhs ,sig)))
