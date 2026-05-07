(in-package :matching)

(declaim (optimize (speed 0) (space 0) (debug 3)))


(declaim (ftype (function (symbol) boolean) pvarsymp))
(defun pvarsymp (sym)
  (eql #\? (char (symbol-name sym) 0)))

(defun pvarsyms-in (expr)
  "Return a list of pattern variable in sexp EXPR."
  (if (atom expr)
      (if (pvarsymp expr) (list expr))
      (union (pvarsyms-in (car expr))
             (pvarsyms-in (cdr expr)))))
