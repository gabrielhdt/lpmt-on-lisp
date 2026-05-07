(defpackage :signature/tests
  (:use :cl :parachute :utilities :kernel))

(in-package :signature/tests)

(define-test basics
  (true (signature-p (make-signature))))
