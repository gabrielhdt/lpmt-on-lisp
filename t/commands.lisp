(defpackage :commands/test
  (:use :cl :utilities :kernel :commands :fiveam))

(in-package :commands/test)

(test defaxiom
  (let ((s (defaxiom I :star nil)))
    (is (and s (signature-p s))))
  (let* ((sig (defaxiom I :star nil))
         (sig (defsym idI (:=> x I x) (:-> x I I) sig)))
    (is (and sig (signature-p sig)))
    (is (null (defsym idI (:=> x I I) (:-> x I I) sig)))))
