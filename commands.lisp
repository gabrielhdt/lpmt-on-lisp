(defpackage :commands
  (:use :cl :kernel)
  (:export
   :are-convertible :not-convertible))

(in-package :commands)

(define-condition not-convertible ()
  (terms)
  (:documentation "Raised when a convertibility test fails."))

(defmacro are-convertible (pt1 pt2)
  (let ((nf1 (gensym))
        (nf2 (gensym)))
    `(let ((,nf1 (snf (scope ,pt1)))
           (,nf2 (snf (scope ,pt2))))
       (when (equalp ,nf1 ,nf2)
         (format nil "~a and ~a are convertible." ,nf1 ,nf2)
         (values ,nf1 ,nf2)))))
