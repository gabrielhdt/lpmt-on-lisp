(in-package :matching)

(declaim (optimize (speed 0) (space 0) (debug 3)))

(defun match* (pats x &optional binds)
  "Match a list of patterns PATS against a list of terms X. PATS can be shorter
than X. It returns three values
- a list of bindings mapping variables of PATS to subterms of X
- the rest of the stack X that has not been matched
- a boolean which is T if the operation succeeded (even if there is no binding
  and all the stack is consumed)."
  (acond2
   ((and (consp pats) (consp x) (match (car pats) (car x) binds))
    (match* (cdr pats) (cdr x) it))
   ((null pats) (values binds x t))
   (t (values nil nil nil))))

(defun match (x y &optional binds)
  "Match term Y against pattern X with already bound meta variables BINDS."
  (acond2
   ((or (eql x y) (eql x :_)) (values binds t))
   ((binding x binds) (match it y binds))
   ((varsym-p x) (values (cons (cons x y) binds) t))
   ((and (abst-p x) (abst-p y)) (match (abst-body x) (abst-body y) binds))
   ((and (appl-p x) (appl-p y) (match (appl-head x) (appl-head y) binds))
    (match (appl-tail x) (appl-tail y) it))
   (t (values nil nil))))

(defun varsym-p (x)
  (and (symbolp x) (eq (char (symbol-name x) 0) #\?)))

(defun binding (x binds)
  "Fetch the binding of variable X in BINDS."
  (labels ((recbind (x binds)
             (aif (assoc x binds)
                  (or (recbind (cdr it) binds)
                      it))))
    (let ((b (recbind x binds)))
      (values (cdr b) b))))

(defun vars-in (expr &optional (atom-p #'atom))
  (if (funcall atom-p expr)
      (if (var-p expr) (list expr))
      (union (vars-in (car expr) atom-p)
             (vars-in (cdr expr) atom-p))))

(defun var<= (v w)
  "Comparison function for variables."
  (string<= (symbol-name v) (symbol-name w)))

(defun var-p (x)
  (and (symbolp x) (eq (char (symbol-name x) 0) #\?)))
