(in-package :lpmt-on-lisp.dk)

(define-condition scoping-error (error)
  ())

(define-condition undeclared-name (scoping-error)
  ((name :initarg :name :reader error-name))
  (:report (lambda (condition stream)
             (format stream "Undeclared name ~s" (error-name condition)))))

(define-condition cant-open-file (scoping-error)
  ((name :initarg :name :reader cant-open-file-name))
  (:report (lambda (condition stream)
             (format stream "Can't open file ~s" (cant-open-file-name condition)))))

(defstruct (handle
            (:constructor %make-handle (module name id))
            (:predicate handlep))
  (module nil :type (or null string) :read-only t)
  (name "" :type string :read-only t)
  (id 0 :type (integer 0) :read-only t))

(let ((counter 0))
  (defun make-handle (module name)
    (%make-handle module name (incf counter))))

(defmethod print-object ((h handle) stream)
  (print-unreadable-object (h stream :type t)
    (format stream "~A/~D" (handle-name h) (handle-id h))))

(defun make-global-table ()
  (make-hash-table :test #'equal))

(defstruct env
  (find-file (lambda (name)
               (declare (ignore name))
               nil))
  (module nil)
  (bound '())
  (rw-ctx '())
  (globals (make-global-table)))

(defun add-search-path (env dir)
  "The environment ENV where Dedukti files can refer to files in DIR.
If a file is in DIR and was already present in ENV, the file in DIR
shall be used."
  (when (uiop:directory-exists-p dir)
    (make-env
     :bound (env-bound env)
     :module (env-module env)
     :rw-ctx (env-rw-ctx env)
     :globals (env-globals env)
     :find-file
     (let ((files (uiop:directory-files dir)))
       (lambda (name)
         (if-let ((f (find-if (lambda (file)
                                (string= (pathname-name file) name))
                              files)))
           (truename f)
           (funcall (env-find-file env) name)))))))

(defun bind (env var)
  (make-env :bound (cons var (env-bound env))
            :find-file (env-find-file env)
            :module (env-module env)
            :rw-ctx (env-rw-ctx env)
            :globals (env-globals env)))

(defun in-module (env mod)
  (make-env :bound (env-bound env)
            :find-file (env-find-file env)
            :module mod
            :rw-ctx (env-rw-ctx env)
            :globals (env-globals env)))

;; Only rewrite rules change shape during scoping so here's the new
;; structure
(defstruct (scoped-rewrite-rule (:include dk-ast:command)) lhs rhs)

(defun rw-ctx-binds (v)
  "(RW-CTX-BINDS V) returns a predicate that contains all rewrite
context bindings that bind the variable V."
  (lambda (bnd)
    (etypecase bnd
      (string (string= v bnd))
      (cons (string= v (car bnd))))))

(defgeneric scope (env dk-ast:term))

(defmethod scope (env (ty dk-ast:type))
  (declare (ignore env ty))
  lpmt-on-lisp.terms:+star+)

(defmethod scope (env (sym dk-ast:name))
  (if-let ((idx (position (dk-ast:name-name sym) (env-bound env) :test #'string=)))
    (lpmt-on-lisp.terms:make-vari idx)
    (if-let ((idx (member-if (rw-ctx-binds (dk-ast:name-name sym)) (env-rw-ctx env))))
      (lpmt-on-lisp.terms:make-pvar (intern (dk-ast:name-name sym)))
      (multiple-value-bind (h present-p) (gethash (dk-ast:name-name sym) (env-globals env))
        (declare (ignore h))
        (if present-p
            ;; TODO edit term symbols to be more efficient
            (lpmt-on-lisp.terms:make-name (dk-ast:name-name sym))
            (error 'undeclared-name :name (dk-ast:name-name sym)))))))

(defmethod scope (env (te dk-ast:wrapped))
  (scope env (dk-ast:wrapped-term te)))

(defmethod scope (env (te dk-ast:arrow))
  (lpmt-on-lisp.terms:make-prod (or (dk-ast:arrow-var te) "_")
                                (scope env (dk-ast:arrow-domain te))
                                (scope (bind env (dk-ast:arrow-var te))
                                       (dk-ast:arrow-range te))))

(defmethod scope (env (te dk-ast:lambda))
  (lpmt-on-lisp.terms:make-abst (dk-ast:lambda-var te)
                                (and (dk-ast:lambda-domain te)
                                     (scope env (dk-ast:lambda-domain te)))
                                (scope (bind env (dk-ast:lambda-var te))
                                       (dk-ast:lambda-body te))))

(defmethod scope (env (te dk-ast:joker))
  (declare (ignore env te))
  (lpmt-on-lisp.terms:make-pvar))

(defmethod scope (env (te dk-ast:appl))
  (lpmt-on-lisp.terms:make-appl (scope env (dk-ast:appl-head te))
                                (scope env (dk-ast:appl-operand te))))

(defmethod scope (env (decl dk-ast:declaration))
  (let ((h (make-handle (env-module env) (dk-ast:declaration-name decl))))
    (prog1 (dk-ast:make-declaration :modifiers (dk-ast:declaration-modifiers decl)
                                :name h
                                :type (scope env (dk-ast:declaration-type decl)))
      (setf (gethash (dk-ast:declaration-name decl) (env-globals env)) h))))

(defmethod scope (env (defn dk-ast:definition))
  (let ((h (make-handle (env-module env) (dk-ast:definition-name defn))))
    (prog1 (dk-ast:make-definition :modifiers (dk-ast:definition-modifiers defn)
                               :name h
                               :type (scope env (dk-ast:definition-type defn))
                               :term (scope env (dk-ast:definition-term defn)))
      (setf (gethash (dk-ast:definition-name defn) (env-globals env)) h))))

(defmethod scope (env (rwr dk-ast:rewrite-rule))
  (assert (null (env-rw-ctx env)))
  (setf (env-rw-ctx env) (dk-ast:rewrite-rule-context rwr))
  (unwind-protect
       (let ((lhs (scope env (dk-ast:rewrite-rule-lhs rwr)))
             (rhs (scope env (dk-ast:rewrite-rule-rhs rwr))))
         (make-scoped-rewrite-rule :lhs lhs :rhs rhs))
    (setf (env-rw-ctx env) nil)))

(defmethod scope (env (req dk-ast:require))
  (if-let ((file (funcall (env-find-file env)
                          (dk-ast:require-module req))))
    (scope (in-module env (dk-ast:require-module req)) (parse file))
    (error 'cant-open-file :name (dk-ast:require-module req))))

(defmethod scope (env (ev dk-ast:eval))
  (let ((te (scope env (dk-ast:eval-term ev))))
    (prog1 (dk-ast:make-eval te)
      (format *error-output* "~%EVALUATE ~a" te))))

(defmethod scope (env (ceq dk-ast:check-eq))
  (let ((tel (scope env (dk-ast:check-eq-left ceq)))
        (ter (scope env (dk-ast:check-eq-right ceq))))
    (prog1 (dk-ast:make-check-eq :negative (dk-ast:check-eq-negative ceq) :left tel :right ter)
      (format *error-output* "~%CHECK ~a == ~a" tel ter))))

(defmethod scope (env (cty dk-ast:check-type))
  (let ((te (scope env (dk-ast:check-type-term cty)))
        (ty (scope env (dk-ast:check-type-type cty))))
    (prog1 (dk-ast:make-check-type :negative (dk-ast:check-type-negative cty)
                                   :term te
                                   :type ty)
      (format *error-output* "~%CHECK ~a : ~a" te ty))))

(defmethod scope (env (inf dk-ast:infer))
  (let ((te (scope env (dk-ast:infer-term inf))))
    (prog1 (dk-ast:make-infer te)
      (format *error-output* "~%INFER ~a" te))))

(defmethod scope (env (pr dk-ast:print))
  (let ((te (scope env (dk-ast:print-term pr))))
    (prog1 (dk-ast:make-print te)
      (format *error-output* "~%~a" (scope env (dk-ast:print-term pr))))))

(defmethod scope (env (cmds list))
  (if (null cmds)
      nil
      (etypecase (car cmds)
        (list (scope env (append (car cmds) (cdr cmds))))
        (dk-ast:command
         (let ((scoped-cmd (scope env (car cmds))))
           (cons scoped-cmd (scope env (cdr cmds))))))))
