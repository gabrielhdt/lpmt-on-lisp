(in-package :miscellaneous/test)

#| Pattern matching and rewrite engine correctness |#

;; (parachute:define-test patterns
;;   (let ((sig (make-signature 'patterns)))
;;     (defaxiom! E :* sig)
;;     (defaxiom! elt E sig)
;;     (defaxiom! elt* E sig)
;;     (defaxiom! Bool :* sig)
;;     (defaxiom! tru Bool sig)
;;     (defaxiom! fls Bool sig)
;;     (defaxiom! id (-> x E E) sig)
;;     (defrule! (id ?x) ?x sig)
;;     (is (lambda (x y) (convertible-p sig x y)) #[=> x E (id x)] #[=> x E x])
;;     (defaxiom! succ (-> x E E) sig)
;;     (defaxiom! pred (-> x E E) sig)
;;     (defrule! (succ (pred ?e)) ?e sig)
;;     (is (lambda (x y) (convertible-p sig x y)) #[succ (pred elt)] #[elt])
;;     (is (lambda (x y) (convertible-p sig x y)) #[succ (pred (succ elt))] #[succ elt])))
