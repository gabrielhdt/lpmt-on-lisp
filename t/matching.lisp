(defpackage :matching/tests
  (:use :cl :utilities :kernel :parachute))

(in-package :matching/tests)

(define-test match
  (multiple-value-bind (b win) (match '(x y) '(x y))
    (true win)
    (true (null b)))
  (multiple-value-bind (b win) (match (make-appl '?x 'y) (make-appl 'x 'y))
    (true win)
    (true (eql (cdr (assoc '?x b)) 'x))))

(define-test vars
  (true (null (set-difference (vars-in '(?x (?y ?z) ?z)) '(?x ?z ?y)))))
