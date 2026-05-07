(defpackage :terms-test
  (:use :cl :5am))

(in-package :terms-test)

(test scope
  (is (equalp (ker:scope '(:-> x x))
              (ker:make-abst 0)))
  (is (equalp (ker:scope '((:-> x x) (:-> x x)))
              (ker:make-appl (ker:make-abst 0) (ker:make-abst 0)))))

(test whnf
  (is (equalp (ker:whnf (ker:scope '((:-> x x) (:-> x (:-> y (y x))))))
              (ker:scope '(:-> x (:-> y (y x)))))))
