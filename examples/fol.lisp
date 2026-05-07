(require :lpmt-on-lisp)
(use-package :lpmt-on-lisp)

;; Use (reset) to reset the signature if needed.

(defaxiom! I :*)
(defaxiom! Prop :*)
(defaxiom! imp (-> ((_ Prop) (_ Prop)) Prop))
(defaxiom! and (-> ((_ Prop) (_ Prop)) Prop))
(defaxiom! or (-> ((_ Prop) (_ Prop)) Prop))
(defaxiom! neg (-> (_ Prop) Prop))
(defaxiom! top Prop)
(defaxiom! bot Prop)
(defaxiom! forall (-> (_ (-> (_ I) Prop)) Prop))
(defaxiom! exists (-> (_ (-> (_ I) Prop)) Prop))
(defaxiom! prf (-> (_ Prop) :*))

(defaxiom! and-i
    (-> ((a prop) (b prop)
         (_ (prf a)) (_ (prf b)))
        (prf (and a b))))
(defaxiom! and-e-l
    (-> ((a prop) (b prop)
         (_ (prf (and a b))))
        (prf a)))
(defaxiom! and-e-r
    (-> ((a Prop) (b Prop)
         (_ (prf (and a b))))
        (prf b)))
(defaxiom! or-i-l
    (-> ((a prop) (b prop)
         (_ (prf a)))
        (prf (or a b))))
(defaxiom! or-i-r
    (-> ((a prop) (b prop)
         (_ (prf b)))
        (prf (or a b))))
(defaxiom! or-e
    (-> ((a prop) (b prop) (c prop)
         (_ (prf (or a b)))
         (_ (-> ((_ (prf a))) (prf c)))
         (_ (-> ((_ (prf b))) (prf c))))
        (prf c)))
(defaxiom! imp-i
    (-> ((a prop) (b prop)
         (_ (-> ((_ (prf a))) (prf b))))
        (prf (imp a b))))
(defaxiom! imp-e                        ;modus ponens
    (-> ((a prop) (b prop)
         (_ (prf (imp a b)))
         (_ (prf a)))
        (prf b)))
(defaxiom! neg-i
    (-> ((a prop)
         (_ (-> ((_ (prf a))) (prf bot))))
        (prf (neg a))))
(defaxiom! neg-e
    (-> ((a prop)
         (_ (prf (neg a)))
         (_ (prf a)))
        (prf bot)))
(defaxiom! bot-c
    (-> ((a prop)
         (_ (-> ((_ (prf (neg a)))) (prf bot))))
        (prf a)))

;; (A -> false) -> false
(defsym! defneg-lr
    (=> (a prop)
        (imp-i (neg a) (imp a bot)
               (=> ((p-neg-a (prf (neg a))))
                   (imp-i a bot
                          (=> ((p-a (prf a)))
                              (neg-e a p-neg-a p-a))))))
    (-> ((a prop))
        (prf (imp (neg a) (imp a bot)))))

;; false -> (A -> false)
(defsym! defneg-rl
    (=> (a prop)
        (imp-i (imp a bot) (neg a)
               (=> ((h (prf (imp a bot))))
                   (neg-i a
                          (=> ((h2 (prf a)))
                              (imp-e a bot h h2))))))
    (-> (a prop)
        (prf (imp (imp a bot) (neg a)))))

;; TODO prove it
(defaxiom! excluded-middle (-> (a prop) (prf (or a (neg a)))))

(defsym! imp-or-lr
    (=> (a prop) (b prop)
        (imp-i (or (neg a) b) (imp a b)
               (=> ((h (prf (or (neg a) b))))
                   (or-e a (neg a) (imp a b)
                         (excluded-middle a)
                         (=> ((ha (prf a))) h) h))))
    (-> (a prop) (b prop)
        (imp (or (neg a) b) (imp a b))))
