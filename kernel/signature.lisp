(in-package :lpmt-on-lisp.signature)

;;; Define signatures and its components: declarations and rewrite rules

(declaim (optimize (speed 0) (space 0) (debug 3)))

(defclass decl () ()
  (:documentation "Declarations"))

(defclass rule-decl (decl)
  ((op :type funid :initarg :op :accessor op)
   (lhs :type list :initarg :lhs :accessor lhs)
   (rhs :type pattern :initarg :rhs :accessor rhs))
  (:documentation "Rewrite rule declarations."))

(defmethod print-object ((decl rule-decl) stream)
  (print-unreadable-object (decl stream)
    (with-slots (op lhs rhs) decl
      (format stream "~a ~a → ~a" op lhs rhs))))

(defclass name-decl (decl)
  ((id :type funid :accessor id :initarg :id)
   (dtype :type term :accessor dtype :initarg :dtype))
  (:documentation "Name declaration, that is, associate a type to a name."))

(defmethod print-object ((decl name-decl) stream)
  (print-unreadable-object (decl stream)
    (with-slots (id dtype) decl
      (format stream "~a: ~a" id dtype))))

(defclass name-defn (name-decl)
  ((definition :type term :accessor definition :initarg :definition))
  (:documentation "Define a name as another term."))

(defstruct (signature (:constructor make-signature*))
  (name 'undefined :type symbol)
  (decls '() :type list))

(declaim (ftype (function (symbol) signature) make-signature))
(defun make-signature (name)
  "Make an empty signature with name NAME."
  (assert (symbolp name))
  (make-signature* :name name))

(defparameter *dummy*
  (make-signature 'dummy))

(define-condition signature-error (error)
  ((signature :initarg :signature :reader signature-error-signature))
  (:documentation "The top class for errors raised when dealing with
signatures. The slot SIGNATURE contains the signature with which the error
occurred."))

(define-condition already-declared (signature-error)
  ((name :type funid :initarg :name :reader already-declared-symbol))
  (:report (lambda (condition stream)
             (format stream "Symbol ~a is already declared ~
or defined in signature ~s."
                     (already-declared-symbol condition)
                     (signature-name (signature-error-signature condition)))))
  (:documentation "Raised when symbol SYMBOL is added more than once to the
signature."))

(define-condition circular-dependency (signature-error)
  ((imported :initarg :imported :reader circular-dependency-imported))
  (:documentation "Raised when imports are circular, that is, A imports B that
imports A."))

(declaim
 (ftype (function (signature funid term &optional term) signature) add-fun))
(defun add-fun (sig funid type &optional definition)
  "Add symbol SYM of type TYPE to signature SIG and return it. The symbol may
have a definition DEFINITION."
  (with-slots (name decls) sig
    (let ((decl (if definition
                    (make-instance 'name-defn
                                   :id funid :dtype type :definition definition)
                    (make-instance 'name-decl :id funid :dtype type))))
     (make-signature*
      :name name
      :decls (cons decl decls)))))

(declaim (ftype (function (signature funid) (values term &optional term)) find-name))
(defun find-name (sig f)
  "Return the type and the definition of name NAME in signature SIG,
or NIL if NAME is not in SIG."
  (let ((decl (find-if (lambda (x)
                         (and (typep x 'name-decl)
                              (lpmt-on-lisp.terms:funid= f (id x))))
                       (signature-decls sig))))
    (assert (not (null decl)))
    (typecase decl
      (name-defn
       (with-slots (dtype definition) decl
         (values dtype definition)))
      (name-decl (slot-value decl 'dtype)))))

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
  (with-slots (decls name) sig
    (multiple-value-bind (op args) (spine lhs)
      ;; Sanity check for rule
      (assert (funidp op))
      (let ((rule (make-instance 'rule-decl :op op :lhs args :rhs rhs)))
       (make-signature*
        :name name
        :decls (cons rule decls))))))

(declaim (ftype (function (signature &optional funid) list) fetch-rules))
(defun fetch-rules (sig &optional f)
  "Fetch all rules defined for name NAME from SIG and its dependencies. If NAME
is `nil', all rules are fetched."
  (remove-if (lambda (d)
               (or (not (typep d 'rule-decl))
                   (and f (not (funid= (slot-value d 'op) f)))))
             (signature-decls sig)))
