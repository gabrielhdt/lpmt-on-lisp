(require :lpmt-on-lisp)

(use-package :commands)

(defaxiom! Set :*)                      ;The type of sorts
(defaxiom! El (-> x Set :*))            ;LPMT types built with encoded sorts
(defaxiom! arr (-> x Set (-> x Set Set))) ;The encoded arrow
(defrule! (El (arr ?x ?y)) (-> x (El ?x) (El ?y))) ;Shallow encoding
(defaxiom! i Set)
(defaxiom! o Set)
(defaxiom! Prf (-> _ (El o) :*))
(defaxiom! impl (-> _ (El o) (-> _ (El o) (El o))))
(defrule! (Prf (impl ?x ?y)) (-> _ (Prf ?x) (Prf ?y)))
(defaxiom! forall (-> x Set (-> y (-> z (El x) (El o)) (El o))))
(defrule! (Prf (forall ?x ?p)) (-> h (El ?x) (Prf (?p h))))

;; A first theorem
(defsym! p-imp-p
    (=> p (El o) (=> x (Prf p) x))
    (Prf (forall o (=> p (El o) (impl p p)))))
