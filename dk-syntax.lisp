(in-package :lpmt-on-lisp.dk-syntax)

(defstruct command)

(defstruct (declaration (:include command)) (modifiers nil) name type)
(defstruct (definition (:include command)) (modifiers nil) name (type nil) term)
(defstruct (rewrite-rule (:include command)) context lhs rhs)
(defstruct (require (:include command) (:constructor make-require (module))) module)
(defstruct (check-eq (:include command)) (negative nil) left right)
(defstruct (check-type (:include command)) (negative nil) term type)
(defstruct (eval (:include command)) steps strat term)
(defstruct (infer (:include command)) term)
(defstruct (print (:include command)) term)

(defstruct term)
(defstruct (type (:include term)))
(defstruct (arrow (:include term)) (var nil) domain range)
(defstruct (name (:include term) (:constructor make-name (name))) name)
(defstruct (lambda (:include term)) var (domain nil) body)
(defstruct (appl (:include term)) head operand)
(defstruct (joker (:include term)))
(defstruct (wrapped (:include term) (:constructor make-wrapped (term))) term)

(defun astp (cmds)
  "Recognizer for a proper Dedukti abstract syntax tree."
  (every (cl:lambda (cmd)
           (or (and (listp cmd) (every #'command-p cmd))
               (command-p cmd)))
         cmds))

(defgeneric eq (x y))

;; Fallback method
(defmethod eq ((x t) (y t))
  (declare (ignore x y))
  nil)

(defmethod eq ((ty1 type) (ty2 type))
  (declare (ignore ty1 ty2))
  t)

(defmethod eq ((x arrow) (y arrow))
  (and (eq (arrow-var x) (arrow-var y))
       (eq (arrow-domain x) (arrow-domain y))
       (eq (arrow-range x) (arrow-range y))))

(defmethod eq ((x name) (y name))
  (eq (name-name x) (name-name y)))

(defmethod eq ((x lambda) (y lambda))
  (and (eq (lambda-var x) (lambda-var y))
       (eq (lambda-domain x) (lambda-domain y))
       (eq (lambda-body x) (lambda-body y))))

;; TODO complete AST equality
