(defpackage :terms-test
  (:use :cl :5am))

(in-package :terms-test)

(test scope
  (is (equalp (terms:scope '(-> x x))
              (terms:make-abst 0)))
  (is (equalp (terms:scope '((-> x x) (-> x x)))
              (terms:make-appl (terms:make-abst 0) (terms:make-abst 0)))))

(test whnf
  (is (equalp (terms:whnf (terms:scope '((-> x x) (-> x (-> y (y x))))))
              (terms:scope '(-> x (-> y (y x)))))))
