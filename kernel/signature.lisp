(in-package :signature)

;;; Define signatures and its components: declarations and rewrite rules

(declaim (optimize (speed 0) (space 0) (debug 3)))

(export
 '(signature signature-p make-signature signature-name
   import-sig
   find-name fetch-rules
   add-name add-rule
   rhs lhs
   apply-substit-rhs rw-substit rw-substit-p))

(defclass decl () ()
  (:documentation "Declarations"))

(defclass rule-decl (decl)
  ((op :type name :initarg :op :accessor op)
   (lhs :type list :initarg :lhs :accessor lhs)
   (rhs :type (function (&rest *) term) :initarg :rhs :accessor rhs))
  (:documentation "Rewrite rule declarations."))

(defclass name-decl (decl)
  ((id :type symbol :accessor id :initarg :id)
   (dtype :type term :accessor dtype :initarg :dtype))
  (:documentation "Name declaration, that is, associate a type to a name."))

(defclass name-defn (name-decl)
  ((definition :type term :accessor defn :initarg :defn))
  (:documentation "Define a name as another term."))

(defstruct (signature (:constructor make-signature*))
  (name 'undefined :type symbol)
  (decls '() :type list)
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
  (make-signature* :name name))

(defun importedp (sig other)
  "Evaluates to `t' if OTHER is already imported in SIG."
  (find-if (lambda (dep) (eql (car dep) (signature-name other)))
           (signature-table sig)))

(defun importdeps (sig other)
  "Import all dependencies of OTHER into SIG"
  (make-signature*
   :name (signature-name sig)
   :decls (signature-decls sig)
   ;; TODO check for circular depedencise
   :table (union (signature-table sig) (signature-table other))))

(declaim (ftype (function (signature signature) signature) import-sig))
(defun import-sig (sig imported)
  "Import signature IMPORTED into signature SIG. All dependencies of IMPORTED
are imported into SIG."
  (if (importedp sig imported)
      sig
      (let ((iname (signature-name imported))
            (idecls (signature-decls imported))
            (nsig (importdeps sig imported)))
        (setf (signature-table nsig)
              (acons iname idecls (signature-table nsig)))
        nsig)))

(declaim (ftype (function (signature name) *) find-name))
(defun find-name (sig name)
  "Return the type and the definition of name NAME in signature SIG, or NIL if
NAME is not in SIG."
  (with-accessors ((id id) (mod module)) name
      (with-slots (table decls name) sig
        (acond
          ((and (eql mod name) (assoc id decls))
           (let ((def (if (typep (cdr it) 'name-defn)
                          (defn (cdr it)))))
             (values (dtype (cdr it)) def)))
          ((aand (assoc mod table) (find id (cdr it) :key #'id))
           (with-slots (type definition) it
             (values type definition)))))))

(declaim
 (ftype (function (signature symbol term &optional term) signature) add-name))
(defun add-name (sig sym type &optional definition)
  "Add symbol SYM of type TYPE to signature SIG and return it. The symbol may
have a definition DEFINITION. If SYM is already in SIG, an error is raised."
  (when (find-name sig (make-name sym (signature-name sig)))
    (error 'already-declared :signature sig :name sym))
  (with-slots (name decls table) sig
    (let ((decl (if definition
                    (make-instance 'name-defn
                                   :id sym :dtype type :definition definition)
                    (make-instance 'name-decl :id sym :dtype type))))
     (make-signature*
      :name name
      :decls (acons sym decl decls)
      :table table))))

;;; Rewrite rules

(defun pvarsym<= (x y)
  (string<= (symbol-name x) (symbol-name y)))

(declaim (ftype (function (signature term *) signature) add-rule))
(defun add-rule (sig lhs rhs)
  "Add the rewrite rule LHS -> RHS to the signature SIG and return the new
signature. LHS is a `term' and RHS must be an expression that evaluates to a term."
  (with-slots (table decls name) sig
    (destructuring-appl (op args) lhs
      (let* ((pvarsyms (mapcar #'id (tm:pvars-in lhs)))
             ;; REVIEW compile FRHS?
             (frhs `(lambda ,(sort pvarsyms #'pvarsym<=) ,rhs))
             (rule (make-instance 'rule-decl :op op :lhs args :rhs frhs)))
       (make-signature*
        :name name
        :decls (cons rule decls)
        :table table)))))

(declaim (ftype (function (signature &optional name) list) fetch-rules))
(defun fetch-rules (sig &optional name)
  "Fetch all rules defined for name NAME from SIG and its dependencies. If NAME
is `nil', all rules are fetched."
  (flet ((of-decls (decls)
           (remove-if (lambda (d)
                        (or (not (typep d 'rule-decl))
                            (and name (eqs (slot-value d 'op) name))))
                      decls)))
    (with-slots (table decls) sig
      (let* ((dep-decls (mapcar #'cdr table))
             (dep-rules (mapcar #'of-decls dep-decls))
             (rules (of-decls decls)))
        (nconc (apply #'nconc dep-rules) rules)))))

;;; RHS and substitutions for rewrite rules

(defun rw-substit-p (thing)
  "THING is a rewrite rule substitution if it's an alist with pattern variables
`pvar' as `car' and terms as `cdr'."
  (when (listp thing)
    (every (lambda (e)
             (when (consp e)
               (and (pvarp (car e))
                    (termp (cdr e)))))
           thing)))
(deftype rw-substit ()
  `(satisfies rw-substit-p))

(declaim (ftype (function (rw-substit *) (values term &optional)) apply-substit-rhs))
(defun apply-substit-rhs (substitution rhs)
  "Apply the SUBSTITITUTION to RHS."
  (let ((sorted-subst
          (sort substitution
                (lambda (b1 b2)
                  (pvarsym<= (id (car b1)) (id (car b2)))))))
    (apply rhs (mapcar #'cdr sorted-subst))))
