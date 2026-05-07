(in-package :signature)

(declaim (optimize (speed 0) (space 0) (debug 3)))

;; A rewriting rule
(defstruct rule
  (lhs '() :type list)                  ;a list of terms
  (rhs (lambda () nil) :type function)  ;a function mapping the variables to a term
  (vars '() :type list))                ;the variables bound in the lhs

(defstruct decl
  (type 'box :type term)
  (definition nil :type (or null term))
  (rules '() :type list))

(defstruct (signature (:constructor make-signature*))
  (name 'undefined :type symbol)
  (table '() :type list))

(define-condition signature-error (error)
  ((signature :initarg signature :accessor signature-error-signature))
  (:documentation "The top class for errors raised when dealing with
signatures. The slot SIGNATURE contains the signature with which the error
occurred."))
(define-condition already-declared (signature-error)
  ((name :initarg :name :accessor already-declared-symbol :type symbol))
  (:documentation "Raised when symbol SYMBOL is added more than once to the
signature"))
(define-condition circular-dependency (signature-error)
  ((imported :initarg :imported :accessor circular-dependency-imported))
  (:documentation "Raised when imports are circular, that is, A imports B that
imports A."))

(declaim (ftype (function (symbol) signature) make-signature))
(defun make-signature (name)
  "Make an empty signature with name NAME."
  (assert (symbolp name))
  (let ((sig (make-signature* :name name)))
    (setf (signature-table sig) (list (cons name '())))
    sig))

(declaim (ftype (function (signature signature) signature) import-sig))
(defun import-sig (sig imported)
  "Import signature IMPORTED into signature SIG. Destructively modifies SIG."
  (with-slots (name table) imported
    (unless (assoc name (signature-table sig))
      (loop for (dep-name . dep-decls) in table do
        (when (eq dep-name (signature-name sig))
          (error 'circular-dependency :signature sig :imported imported))
        (unless (assoc dep-name (signature-table sig))
          (setf (signature-table sig)
                (acons dep-name dep-decls (signature-table sig)))))))
  sig)

(declaim (ftype (function (signature name) *) find-sig))
(defun find-sig (sig name)
  "Return the the type, the definition and the rules of symbol NAME
in signature SIG, or NIL if NAME is not in SIG."
  (with-accessors ((id id) (mod module)) name
      (with-slots (table name) sig
        (aif (assoc mod table)
             (aif (assoc (symb id) (cdr it))
                  (with-slots (definition type rules) (cdr it)
                    (values type definition rules)))))))

(declaim
 (ftype (function (signature name term &optional term) signature) add-sig))
(defun add-sig (sig sym type &optional definition)
  "Add symbol SYM of type TYPE to signature SIG and return it. The symbol may
have a definition DEFINITION. If SYM is already in SIG, an error is raised."
  (when (find-sig sig sym)
    (error 'already-declared :signature sig :name (id sym)))
  (with-slots (name table) sig
    (let* ((decl (make-decl :type type :definition definition))
           (prev-decls (cdr (assoc name table)))
           (mapping (cons name (acons sym decl prev-decls))))
      (make-signature*
       :name name
       :table (subst-if mapping
                        (lambda (tree)
                          (and (consp tree) (eql (car tree) name)))
                        table)))))

(declaim (ftype (function (signature term function list) signature) add-rule))
(defun add-rule (sig lhs rhs vars)
  "Add the rule LHS -> RHS to the signature SIG and return the new signature.
VARS contain the pattern variables."
  (destructuring-appl (sym args) lhs
    ;; Retriver module of SYM here
    ;; sanity check for rule
    (aif (assoc (module sym) (signature-table sig))
         (multiple-value-bind (ty defn rs) (find-sig sig sym)
           (let* ((rs (cons (make-rule :lhs args :rhs rhs :vars vars) rs))
                  (decl (make-decl :type ty :definition defn :rules rs))
                  (mapping (subst-if (cons sym decl)
                                     (lambda (tree)
                                       (and (consp tree) (eql (car tree) sym)))
                                     (cdr it)))
                  (table (subst-if (cons (car it) mapping)
                                   (lambda (tree)
                                     (and (consp tree)
                                          (eql (car tree) (module sym))))
                                   (signature-table sig))))
             (make-signature* :name (signature-name sig)
                              :table table)))
         (error 'not-found :symbol sym :signature sig))))
