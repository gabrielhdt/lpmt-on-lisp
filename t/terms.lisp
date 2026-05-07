(defpackage :terms-test
  (:use :cl :5am))

(in-package :terms-test)

(test scope
  (is (equalp (commands:scope '(:-> x x))
              (ker:make-abst 0)))
  (is (equalp (commands:scope '((:-> x x) (:-> x x)))
              (ker:make-appl (ker:make-abst 0) (ker:make-abst 0)))))

(test whnf
  (is (equalp (ker:whnf nil (commands:scope '((:-> x x) (:-> x (:-> y (y x))))))
              (commands:scope '(:-> x (:-> y (y x)))))))
