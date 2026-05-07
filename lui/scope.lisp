(in-package :scope)

(declaim (ftype (function (* &optional keyword list) *) scope))
(defun scope (pt &optional m v)
  "Transform a pre term PT that stand for a term if M is `nil', a rewrite rule
left-hand side (LHS) if M is `:lhs' or a rewrite-rule right-hand side (RHS) if M
is `:rhs' into an expression that evaluates to a kernel (either a term, a LHS or
a RHS). Argument V contains the variables of the traversed binders."
  (acond
   ((eql pt :box) (error "[box] cannot be used in the syntax."))
   ((or (eql pt :star) (eql pt :*)) +star+)
   ((and (symbolp pt) (position pt v)) (make-vari it pt))   ;bound variable
   ((and (symbolp pt) (varsym-p pt))       ;pattern variables
    (case m
      (:rhs pt)
      (:lhs `',pt)
      (t (error "Pattern variables not allowed in ~a." m))))
   ((symbolp pt) (make-name :id `',pt))     ;symbol of signature
   ((and (listp pt) (symbolp (car pt)) (equalp (symbol-name (car pt)) "->"))
    (destructuring-bind (l id domain range) pt
      (declare (ignore l))
      `(make-prod ,(scope domain m v) ,(scope range m (cons id v)))))
   ((and (listp pt) (symbolp (car pt)) (equalp (symbol-name (car pt)) "=>"))
    (destructuring-bind (l id domain body) pt
      (declare (ignore l))
      `(make-abst ,(scope domain m v) ,(scope body m (cons id v)))))
   ((consp pt) (scope* (car pt) (cdr pt) m v))
   (t nil)))

(declaim (ftype (function (* list &optional keyword list) *) scope*))
(defun scope* (hd pts &optional m v)
  "Transform the pre-term application of function HD to arguments PTS into a
form that yield a term when evaluated. Arguments M and V are the same as for
`scope'."
  (labels ((self (pts acc)
             (if (endp pts) acc
                 (self (cdr pts) `(make-appl ,acc ,(scope (car pts) m v))))))
    (self pts (scope hd m v))))

(defdelim #\[ #\] (&rest args)
  (scope args))
