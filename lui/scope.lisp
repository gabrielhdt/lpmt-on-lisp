(in-package :lpmt-on-lisp)

(defun pvarsymp (thing)
  "True if THING is a symbol that stand for a pattern variable, that is, a
symbol prefixed by a question mark ?."
  (and (symbolp thing) (eql #\? (char (symbol-name thing) 0))))

(defun wildcardp (thing)
  "Is true if THING is a wildcard _."
  (when (symbolp thing)
    (eql (symbol-name thing) "_")))

(declaim (ftype (function ((or atom list) &optional list) *) scope))
(defun scope (exp &optional vars)
  "Transform a lisp expression EXP into another expression that
evaluates to a term or pattern as defined in the kernel. Writing S for symbols
E for lisp expressions and * for a list, the grammar of acceptable lisp
expressions E is

E ::= S
    | (-> ((S E)*) E) | (-> (S E) E)
    | (=> ((S E)*) E) | (=> (S E) E)
    | (E E*)

and the semantics are
- if E is S, it is a bound variable if S is in argument VARS, otherwise it is a
  name
- if E is (-> ((S E1)) E2), it is a product binding variable S of type E1 in E2
- if E is (-> (S E1) E2), it is the same as (-> ((S E1)) E2)
- if E is (=> ((S E1)) E2), it is a lambda abstraction binding variable S of type
  E1 in E2,
- if E is (=> (S E1) E2), it is the same as (=> ((S E1)) E2)
- if E is (F U*), it is the application of F to arguments U*."
  (acond
   ((eql exp :box) (error "[box] cannot be used in the syntax."))
   ((or (eql exp :star) (eql exp :*)) '+star+)
   ((and (symbolp exp) (position exp vars))
    `(make-vari ,it))
   ((pvarsymp exp)
    `(make-pvar ',exp))
   ((wildcardp exp)
    `(make-pvar))
   ((symbolp exp)
    `(make-name ',exp))
   ((and (listp exp) (triplep exp) (symbolp (car exp))
         (equalp (symbol-name (car exp)) "->"))
    (destructuring-bind (l bindings range) exp
      (declare (ignore l))
      (labels ((scope* (bds vars)
                 (if (null bds)
                     (scope range vars)
                     (destructuring-bind ((var dom) &rest rest) bds
                       `(make-prod
                         ,(symbol-name var)
                         ,(scope dom vars)
                         ,(scope* rest (cons var vars)))))))
        (cond
          ((null bindings)
           (error "A product [->] must have at least one binding. ~
The given product ~a has none." exp))
          ((listp (car bindings))
           (scope* bindings vars))
          ((symbolp (car bindings))
           (scope* (list bindings) vars))))))
   ((and (listp exp) (triplep exp) (symbolp (car exp))
         (equalp (symbol-name (car exp)) "=>"))
    (destructuring-bind (l bindings body) exp
      (declare (ignore l))
      (labels ((scope* (bds vars)
                 (if (null bds)
                     (scope body vars)
                     (destructuring-bind ((var dom) &rest rest) bds
                       `(make-abst
                         ,(symbol-name var)
                         ,(scope dom vars)
                         ,(scope* rest (cons var vars)))))))
        (cond
          ((null bindings)
           (error "Abstractions [=>] must have at least one binding. ~
The abstraction ~a has none." exp))
          ((listp (car bindings))
           (scope* bindings vars))
          ((symbolp (car bindings))
           (scope* (list bindings) vars))))))
   ((and (consp exp) (not (singlep exp)))
    `(make-appl ,(scope (car exp) vars)
                ,@(mapcar (lambda (e) (scope e vars)) (cdr exp))))
   (t (error "Could not scope expression \"~a\"" exp))))

(set-dispatch-macro-character #\# #\%
  (lambda (stream c1 c2)
    (declare (ignore c1 c2))
    (scope (read stream t nil t))))
