(in-package :commands/test)

;; (parachute:define-test defaxiom
;;   (let* ((sig (make-signature 'defaxiom))
;;          (sig (defaxiom I :star sig))
;;          (sig (defsym idI (=> x I x) (-> x I I) sig)))
;;     (parachute:with-shuffling
;;       (true sig)
;;       (true (signature-p sig))
;;       (fail (defsym err (=> x I I) (-> x I I) sig)))))

;; (parachute:define-test defrule
;;     (let* ((sig (make-signature 'defrule))
;;            (sig (defaxiom I :star sig))
;;            (sig (defaxiom idI (-> x I I) sig))
;;            (sig (defrule (idI ?x) ?x sig)))
;;       (parachute:with-shuffling
;;         (true sig)
;;         (true (signature-p sig))
;;         (is equalp (whnf sig #[idI x]) 'x))))

;; (parachute:define-test pairs
;;   (let* ((sig (make-signature 'pairs))
;;          (sig (defaxiom I :star sig))
;;          (sig (defaxiom Pair :star sig))
;;          (sig (defaxiom our-cons (-> _ I (-> _ I Pair)) sig))
;;          (sig (defaxiom our-car (-> _ Pair I) sig))
;;          (sig (defrule (our-car (our-cons ?x :_)) ?x sig)))
;;     (parachute:with-shuffling
;;      (is equalp (whnf sig #[our-car (our-cons x x)]) 'x)
;;      (isnt equalp (whnf sig #[our-car (our-cons x y)]) 'y))))
