(in-package :lpmt-on-lisp.signature)

;;; Define signatures and its components: declarations and rewrite rules

(declaim (optimize (speed 0) (space 0) (debug 3)))

(defclass decl () ()
  (:documentation "Declarations"))

(defclass rule-decl (decl)
  ((op :type name :initarg :op :accessor op)
   (lhs :type list :initarg :lhs :accessor lhs)
   (rhs :type pattern :initarg :rhs :accessor rhs))
  (:documentation "Rewrite rule declarations."))

(defclass name-decl (decl)
  ((id :type symbol :accessor id :initarg :id)
   (dtype :type term :accessor dtype :initarg :dtype))
  (:documentation "Name declaration, that is, associate a type to a name."))

(defclass name-defn (name-decl)
  ((definition :type term :accessor definition :initarg :definition))
  (:documentation "Define a name as another term."))

(defstruct (signature (:constructor make-signature*))
  (name 'undefined :type symbol)
  (decls '() :type list)
  (table '() :type list))

(defmethod print-object ((decl rule-decl) stream)
  (with-slots (op lhs rhs) decl
    (format stream "(~a ~a --> ~a)" op lhs rhs)))

(define-condition signature-error (error)
  ((signature :initarg :signature :reader signature-error-signature))
  (:documentation "The top class for errors raised when dealing with
signatures. The slot SIGNATURE contains the signature with which the error
occurred."))

(define-condition already-declared (signature-error)
  ((name :initarg :name :reader already-declared-symbol :type symbol))
  (:report (lambda (condition stream)
             (format stream "Symbol ~s is already declared ~
or defined in signature ~s."
                     (already-declared-symbol condition)
                     (signature-name (signature-error-signature condition)))))
  (:documentation "Raised when symbol SYMBOL is added more than once to the
signature."))

(define-condition circular-dependency (signature-error)
  ((imported :initarg :imported :reader circular-dependency-imported))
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
      :decls (cons decl decls)
      :table table))))

(declaim (ftype (function (signature name) *) find-name))
(defun find-name (sig name)
  "Return the type and the definition of name NAME in signature SIG, or NIL if
NAME is not in SIG."
  (flet ((get-defn (decl)
           (when (typep decl 'name-defn)
             (definition decl)))
         (find-decls (id decls)
           (assert (symbolp id))
           (find-if (lambda (x)
                      (and (typep x 'name-decl)
                           (eql id (id x))))
                    decls)))
    (with-accessors ((id id) (mod module)) name
      (with-slots (table decls name) sig
        (acond
          ((and (or (null mod) (eql mod name))
                (find-decls id decls))
           (values (dtype it) (get-defn it)))
          ((aand (assoc mod table)
                 (find-decls id decls))
           (with-slots (dtype definition) it
             (values (dtype it) (get-defn it)))))))))

;;; Rewrite rules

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

(declaim (ftype (function (rw-substit pattern) (values term &optional)) apply-substit-rhs))
(defun apply-substit-rhs (substitution rhs)
  "Apply the SUBSTITITUTION to RHS."
  (atmap-atomos (if (pvarp it)
                    (cdr (assoc-if (curry #'eqs it) substitution))
                    it)
    rhs))

(defun pvarsym<= (x y)
  (string<= (symbol-name x) (symbol-name y)))

(declaim (ftype (function (signature pattern pattern) signature) add-rule))
(defun add-rule (sig lhs rhs)
  "Add the rewrite rule LHS -> RHS to the signature SIG and return the new
signature. LHS is a pattern and RHS is a term."
  (with-slots (table decls name) sig
    (destructuring-appl (op args) lhs
      ;; Sanity check for rule
      (assert (namep op))
      (let ((rule (make-instance 'rule-decl :op op :lhs args :rhs rhs)))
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
                            (and name (not (eqs (slot-value d 'op) name)))))
                      decls)))
    (with-slots (table decls) sig
      (let* ((dep-decls (mapcar #'cdr table))
             (dep-rules (mapcar #'of-decls dep-decls))
             (rules (of-decls decls)))
        (nconc (apply #'nconc dep-rules) rules)))))
