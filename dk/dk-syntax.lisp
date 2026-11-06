(in-package :lpmt-on-lisp.dk-syntax)

(defstruct command)

(defstruct (declaration (:include command)) (modifiers nil) name type)
(defstruct (definition (:include command)) (modifiers nil) name (type nil) term)
(defstruct (rewrite-rule (:include command)) context lhs rhs)
(defstruct (require (:include command) (:constructor make-require (module))) module)
(defstruct (check-eq (:include command)) (negative nil) left right)
(defstruct (check-type (:include command)) (negative nil) term type)
(defstruct (eval (:include command) (:constructor make-eval%)) (steps 0) strat term)
(defun make-eval (term &key (steps 0) strat)
  (assert (or (null strat) (member strat (list :whnf :snf :hnf)))
          (strat)
          "Unknown strategy ~S"
          strat)
  (cl:check-type steps (integer 0))
  (make-eval% :steps steps :strat strat :term term))
(defstruct (infer (:include command) (:constructor make-infer (term))) term)
(defstruct (print (:include command) (:constructor make-print (term))) term)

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

(defmethod eq ((x t) (y t))
  (equalp x y))

(defmethod eq ((x lpmt-on-lisp.terms:term) (y lpmt-on-lisp.terms:term))
  (lpmt-on-lisp.terms:eqs x y))
