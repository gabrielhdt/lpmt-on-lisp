(in-package :lpmt-on-lisp.dk)

(define-condition scoping-error (error)
  ())

(define-condition undeclared-name  (scoping-error)
  ((name :initarg :name :reader error-name)))

(defstruct (handle
            (:constructor %make-handle (name id))
            (:predicate handlep))
  (name "" :type string :read-only t)
  (id 0 :type (integer 0) :read-only t))

(let ((counter 0))
  (defun make-handle (name)
    (%make-handle name (incf counter))))

(defmethod print-object ((h handle) stream)
  (print-unreadable-object (h stream :type t)
    (format stream "~A/~D" (handle-name h) (handle-id h))))

(defun make-global-table ()
  (make-hash-table :test #'equal))

(defstruct env
  (bound '())
  (rw-ctx '())
  (globals (make-global-table)))

(defun bind (env var)
  (make-env :bound (cons var (env-bound env))
            :rw-ctx (env-rw-ctx env)
            :globals (env-globals env)))

;; Only rewrite rules change shape during scoping so here's the new
;; structure
(defstruct (scoped-rewrite-rule (:include command)) lhs rhs)

(defgeneric scope (env term))

(defmethod scope (env (ty dk-type))
  (declare (ignore env ty))
  lpmt-on-lisp.terms:+star+)

(defmethod scope (env (sym dk-name))
  (if-let ((idx (position (dk-name-name sym) (env-bound env))))
    (lpmt-on-lisp.terms:make-vari idx)
    (if-let ((idx (member (dk-name-name sym) (env-rw-ctx env))))
      (lpmt-on-lisp.terms:make-pvar (intern (dk-name-name sym)))
      (multiple-value-bind (h present-p) (gethash (dk-name-name sym) (env-globals env))
        (declare (ignore h))
        (if present-p
            ;; TODO edit term symbols to be more efficient
            (lpmt-on-lisp.terms:make-name (dk-name-name sym))
            (error 'undeclared-name :name (dk-name-name sym)))))))

(defmethod scope (env (te dk-wrapped))
  (scope env (dk-wrapped-term te)))

(defmethod scope (env (te dk-arrow))
  (lpmt-on-lisp.terms:make-prod "_"
                                (scope env (dk-arrow-domain te))
                                (scope env (dk-arrow-range te))))

(defmethod scope (env (te dk-dep-arrow))
  (lpmt-on-lisp.terms:make-prod (dk-dep-arrow-var te)
                                (scope env (dk-dep-arrow-domain te))
                                (scope (bind env (dk-dep-arrow-var te))
                                       (dk-dep-arrow-range te))))

(defmethod scope (env (te dk-lambda))
  (lpmt-on-lisp.terms:make-abst (dk-lambda-var te)
                                (scope env (dk-lambda-domain te))
                                (scope (bind env (dk-lambda-var te))
                                       (dk-lambda-body te))))

(defmethod scope (env (te dk-lambda*))
  (lpmt-on-lisp.terms:make-abst (dk-lambda*-var te)
                                nil
                                (scope (bind env (dk-lambda*-var te))
                                       (dk-lambda*-body te))))

(defmethod scope (env (te dk-joker))
  (declare (ignore env te))
  (lpmt-on-lisp.terms:make-pvar))

(defmethod scope (env (te dk-appl))
  (lpmt-on-lisp.terms:make-appl (scope env (dk-appl-head te))
                                (scope env (dk-appl-operand te))))

(defmethod scope (env (decl dk-declaration))
  (let ((h (make-handle (dk-declaration-name decl))))
    (prog1 (make-dk-declaration :modifiers (dk-declaration-modifiers decl)
                                :name h
                                :type (scope env (dk-declaration-type decl)))
      (setf (gethash (dk-declaration-name decl) (env-globals env)) h))))

(defmethod scope (env (defn dk-definition))
  (let ((h (make-handle (dk-definition-name defn))))
    (prog1 (make-dk-definition :modifiers (dk-definition-modifiers defn)
                               :name h
                               :type (scope env (dk-definition-type defn))
                               :term (scope env (dk-definition-term defn)))
      (setf (gethash (dk-definition-name defn) (env-globals env)) h))))

(defmethod scope (env (rwr dk-rewrite-rule))
  (assert (null (env-rw-ctx env)))
  (setf (env-rw-ctx env) (dk-rewrite-rule-context rwr))
  (unwind-protect
       (let ((lhs (scope env (dk-rewrite-rule-lhs rwr)))
             (rhs (scope env (dk-rewrite-rule-rhs rwr))))
         (make-scoped-rewrite-rule :lhs lhs :rhs rhs))
    (setf (env-rw-ctx env) nil)))

(defmethod scope (env (req dk-require))
  (declare (ignore env req))
  (assert nil () ""))

(defmethod scope (env (ev dk-eval))
  (declare (ignore env))
  (format *error-output* "EVALUATE ~a" (dk-eval-term ev)))

(defmethod scope (env (cmds list))
  (if (null cmds)
      env
      (let ((cmd (car cmds)))
        (check-type cmd command)
        (scope (scope env cmd)
               (cdr cmds)))))
