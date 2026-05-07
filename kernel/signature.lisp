(in-package :kernel)

(export '(signature signature-p make-signature find-sig add-sig
          rule rule-p add-rule))

(declaim (optimize (speed 0) (space 0) (debug 3)))

;; A rewriting rule
(defstruct rule
  (lhs '() :type list)                  ;a list of terms
  (rhs (lambda () nil) :type function)  ;a function mapping the variables to a term
  (vars '() :type list))                ;the variables bound in the lhs

(defstruct decl
  (type 'box :type term)
  (definition nil :type (or null term))
  (rules nil :type list))

(defun signature-p (thing)
  (and (listp thing)
       (every (lambda (e)
                (and (consp e)
                     (symbolp (car e))
                     (decl-p (cdr e))))
              thing)))
(deftype signature () (and 'list '(satisfies signature-p)))
(defun make-signature () 'nil)

(declaim (ftype (function (signature symbol)
                          (values term (or null term) list)) find-sig))
(defun find-sig (sig sym)
  "Return the type, the definition and the rules of symbol SYM in signature
SIG."
  (aif (assoc sym sig)
       (with-slots (definition type rules) (cdr it)
         (values type definition rules))))

(declaim
 (ftype (function (signature symbol term &optional term) signature) add-sig))
(defun add-sig (sig sym type &optional definition)
  "Add symbol SYM of type TYPE to signature SIG. The symbol may have a
definition DEFINITION."
  (acons sym (make-decl :type type :definition definition :rules nil) sig))

(declaim (ftype (function (signature term function list) signature) add-rule))
(defun add-rule (sig lhs rhs vars)
  (multiple-value-bind (sym args) (get-args lhs)
    ;; sanity check for rule
    (aif (find-sig sig sym)
         (multiple-value-bind (type definition rules) it
           (let* ((rules (cons (make-rule :lhs args :rhs rhs :vars vars)
                               rules))
                  (decl (make-decl
                         :type type :definition definition :rules rules)))
             (subst-if (cons sym decl)
                       (lambda (tree)
                         (and (consp tree)
                              (symbolp (car tree))
                              (eql (car tree) sym)))
                       sig))))))
