(defpackage :commands/tests
  (:use :cl :utilities :kernel :commands :parachute))

(in-package :commands/tests)

(define-test defaxiom
  (let* ((sig (defaxiom I :star nil))
         (sig (defsym idI (:=> x I x) (:-> x I I) sig)))
    (with-shuffling
      (true sig)
      (true (signature-p sig))
      (false (defsym idI (:=> x I I) (:-> x I I) sig)))))
