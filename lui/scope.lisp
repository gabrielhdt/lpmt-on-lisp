(in-package :lpmt-on-lisp)

(defun pvarsymp (thing)
  "True if THING is a symbol that stand for a pattern variable, that is, a
symbol prefixed by a question mark ?."
  (and (symbolp thing) (eql #\? (char (symbol-name thing) 0))))

(defun wildcardp (thing)
  "Is true if THING is a wildcard _."
  (when (symbolp thing)
    (eql (symbol-name thing) "_")))

(defstruct (env (:constructor %make-env))
  (signature sig:*dummy* :type sig:signature)
  (globals (make-hash-table :test 'equal))
  (bound '()))

(defun make-env (name)
  (%make-env :signature (sig:make-signature name)))

(defparameter *env* (make-env 'default))

(declaim (ftype (function (env atom) env) bind))
(defun bind (env var)
  (%make-env :signature (env-signature env)
             :globals (env-globals env)
             :bound (cons var (env-bound env))))

(declaim (ftype (function (env) symbol) env-name))
(defun env-name (env)
  (sig:signature-name (env-signature env)))

(declaim (ftype (function (env t &optional t) t) env-register))
(defun env-register (env ident &optional module)
  (let* ((mod (or module (env-name env)))
         (f (make-funid mod ident)))
    (setf (gethash (cons mod ident) (env-globals env)) f)))

(defun env-find (env ident &optional module)
  (let ((module (or module (env-name env))))
    (gethash (cons module ident) (env-globals env))))

(declaim (ftype (function ((or list symbol) string) t) binder-keyword-p))
(defun binder-keyword-p (sexp name)
  "Is SEXP a keyword for a binder whose name is NAME?"
  (and (symbolp sexp)
       (string= (symbol-name sexp) name)))

(declaim (ftype (function (env (or atom list)) lpmt-on-lisp.terms:term) parse))
(defun parse (env exp)
  "Transform a lisp expression EXP into another expression that
evaluates to a term or pattern as defined in the kernel. Writing S for symbols
E for lisp expressions and * for a list, the grammar of acceptable lisp
expressions E is

E ::= S | \"*\"
    | (pi ((S E)*) E)
    | (lamb ((S E)*) E)
    | (E E*)

and the semantics are
- if E is *, then it is the star sort, also called type
- if E is S, it is a bound variable if S is in argument VARS, otherwise it is a
  name
- if E is (pi ((S E1)) E2), it is a product binding variable S of type E1 in E2
- if E is (lamb ((S E1)) E2), it is a lambda abstraction binding variable S of type
  E1 in E2,
- if E is (F U*), it is the application of F to arguments U*."
  (typecase exp
    (symbol
     (case exp
       (:box (error "[box] can't be used in the syntax"))
       (* +star+)
       (t (acond
           ((position exp (env-bound env)) (make-vari it))
           ((pvarsymp exp) (make-pvar exp))
           ((wildcardp exp) (make-pvar))
           (t (multiple-value-bind (funid ok) (env-find env exp)
                (if ok
                    funid
                    (error "Can't find function identifier ~s" exp))))))))
    (cons
     (let ((head (car exp)))
       (cond
         ((binder-keyword-p head "LAMB")
          (destructuring-bind (bindings body) (cdr exp)
            (parse-binder #'make-abst env bindings body)))
         ((binder-keyword-p head "PI")
          (destructuring-bind (bindings body) (cdr exp)
            (parse-binder #'make-prod env bindings body)))
         (t (parse-application env exp)))))
    (t (error "Ill formed term expression ~a" exp))))

(defun parse-binder (cons env bindings body)
  (if (null bindings)
      (parse env body)
      (let ((bd (car bindings)))
        (typecase bd
          (symbol (funcall cons (symbol-name bd) nil (parse (bind env bd) body)))
          (cons (destructuring-bind (var ty) bd
                  (funcall cons
                           (symbol-name var)
                           (parse env ty)
                           (parse-binder cons (bind env var) (cdr bindings) body))))
          (t (error "Ill-formed bindings ~a" bindings))))))

(defun parse-application (env exp)
  (apply #'make-appl
         (parse env (car exp))
         (mapcar (lambda (e) (parse env e)) (cdr exp))))
