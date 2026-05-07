(defpackage :scope
  (:documentation "The module scope define a simple grammar to create easily
terms of the kernel. The functions defined here transform lisp expressions (or
`pre-terms') into other lisp expressions that when evaluated, create a kernel
term.")
  (:use :cl :utilities :kernel)
  (:export :term))

(in-package :scope)

(defun term (pt &optional m v)
  "Transform a pre term PT that stand for a term if M is `nil', a rewrite rule
left-hand side (LHS) if M is `:lhs' or a rewrite-rule right-hand side (RHS) if M
is `:rhs' into an expression that evaluates to a kernel (either a term, a LHS or
a RHS)."
  (acond
   ((eql pt :box) (error "[box] cannot be used in the syntax."))
   ((or (eql pt :star) (eql pt :*)) :star)
   ((and (symbolp pt) (position pt v)) it) ;bound variable
   ((and (symbolp pt) (varsym-p pt))          ;pattern variables
    (case m
      (:rhs pt)
      (:lhs `',pt)
      (t (error "Pattern variables not allowed in ~a." m))))
   ((symbolp pt) `',pt)                       ;symbol of signature
   ((and (listp pt) (symbolp (car pt)) (equalp (symbol-name (car pt)) "->"))
    (destructuring-bind (l id domain range) pt
      (declare (ignore l))
      `(make-prod ,(term domain m v) ,(term range m (cons id v)))))
   ((and (listp pt) (symbolp (car pt)) (equalp (symbol-name (car pt)) "=>"))
    (destructuring-bind (l id domain body) pt
      (declare (ignore l))
      `(make-abst ,(term domain m v) ,(term body m (cons id v)))))
   ((consp pt) (appl (car pt) (cdr pt) m v))
   (t (error "Unknown term"))))

(defun appl (hd pts &optional m v)
  "Transform the pre-term application of HD to PTS in mode M and with variables
V."
  (labels ((self (pts acc)
             (if (endp pts) acc
                 (self (cdr pts) `(make-appl ,acc ,(term (car pts) m v))))))
    (self pts (term hd m v))))

(defdelim #\[ #\] (&rest args)
  `(term ',args))
