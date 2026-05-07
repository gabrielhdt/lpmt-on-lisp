(in-package :scope)

(defun pvarsymp (thing)
  "True if THING is a symbol that stand for a pattern variable, that is, a
symbol prefixed by a question mark ?."
  (and (symbolp thing) (eql #\? (char (symbol-name thing) 0))))

(defun wildcardp (thing)
  "Is true if THING is a wildcard _."
  (when (symbolp thing)
    (eql (symbol-name thing) "_")))

(declaim (ftype (function (list) *) scope))
(defun scope (exp)
  "Transform a lisp expression EXP into another expression that
evaluates to a term or pattern as defined in the kernel. Writing S for symbols
E for lisp expressions and * for a list, the grammar of acceptable lisp
expressions E is

E ::= S | (-> S E) | (=> S E) | (E E*)

and the semantics are
- if E is S, it is a bound variable if S is in argument V, otherwise it is a
  name
- if E is (-> S E), it is a product binding variable S in E
- if E is (=> S E), it is a lambda abstraction binding variable S in E,
- if E is (E E*), it is the application of E to arguments E*."
  (if (and (listp exp) (singlep exp))
      (scope* (car exp) nil)
      (scope* exp nil)))

(defun scope* (exp vars)
  "Same as `scope' but EXP is either a list of more than one element or an atom."
  (acond
    ((eql exp :box) (error "[box] cannot be used in the syntax."))
    ((or (eql exp :star) (eql exp :*)) '+star+)
    ((and (symbolp exp) (position exp vars))
     `(make-vari ,it ',exp))
    ((pvarsymp exp)
     `(make-pvar ',exp))
    ((wildcardp exp)
     `(make-pvar))
    ((symbolp exp)
     `(make-name ',exp))
    ((and (listp exp) (symbolp (car exp)) (equalp (symbol-name (car exp)) "->"))
     (destructuring-bind (l id domain range) exp
       (declare (ignore l))
       `(make-prod ,(scope* domain vars) ,(scope* range (cons id vars)))))
    ((and (listp exp) (symbolp (car exp)) (equalp (symbol-name (car exp)) "=>"))
     (destructuring-bind (l id domain body) exp
       (declare (ignore l))
       `(make-abst ,(scope* domain vars) ,(scope* body (cons id vars)))))
    ((consp exp)
     `(make-appl ,(scope* (car exp) vars)
                 ,@(mapcar (lambda (e) (scope* e vars)) (cdr exp))))
    (t nil)))

(defdelim #\[ #\] (&rest args)
  (scope args))
