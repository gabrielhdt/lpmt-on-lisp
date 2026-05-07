(defpackage :commands/tests
  (:use :cl :utilities :kernel :commands :parachute))

(in-package :commands/tests)

(define-test defaxiom
  (let* ((sig (make-signature))
         (sig (defaxiom I :star sig))
         (sig (defsym idI (:=> x I x) (:-> x I I) sig)))
    (with-shuffling
      (true sig)
      (true (signature-p sig))
      (false (defsym idI (:=> x I I) (:-> x I I) sig)))))

(define-test defrule
    (let* ((sig (make-signature))
           (sig (defaxiom I :star sig))
           (sig (defaxiom idI (:-> x I I) sig))
           (sig (defrule (idI ?x) ?x sig)))
      (with-shuffling
        (true sig)
        (true (signature-p sig))
        (is equalp (whnf sig (scope '(idI x))) 'x))))

(define-test pairs
  (let* ((sig (make-signature))
         (sig (defaxiom I :star sig))
         (sig (defaxiom Pair :star sig))
         (sig (defaxiom our-cons (:-> _ I (:-> _ I Pair)) sig))
         (sig (defaxiom our-car (:-> _ Pair I) sig))
         (sig (defrule (our-car (our-cons ?x :_)) ?x sig)))
    (with-shuffling
     (is equalp (whnf sig (scope '(our-car (our-cons x x)))) 'x)
     (isnt equalp (whnf sig (scope '(our-car (our-cons x y)))) 'y))))
