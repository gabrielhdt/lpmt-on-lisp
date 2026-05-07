(in-package :kernel/test)

(parachute:define-test term)

(parachute:define-test constructor
  :parent term
  (true (varip (make-vari 0)))
  (true (namep (make-name 'x)))
  (true (and (sortp +star+) (starp +star+)))
  (true (sortp +box+))
  (true (applp (make-appl (make-vari 0) (make-vari 0)))))

(parachute:define-test syntactic-equality
  :parent term
  (is eqs (make-vari 0) (make-vari 0))
  (is eqs (make-vari 0 'foo) (make-vari 0 'bar))
  (isnt eqs (make-vari 0) (make-vari 1))
  (isnt eqs (make-vari 0 'foo) (make-vari 1 'foo))
  (is eqs (make-name 'x) (make-name 'x))
  (isnt eqs (make-name 'x) (make-name 'y))
  (is eqs
      (make-appl (make-vari 0) (make-vari 2))
      (make-appl (make-vari 0) (make-vari 2)))
  (is eqs
      (make-abst +star+ (make-vari 0))
      (make-abst +star+ (make-vari 0))))

(parachute:define-test substitution
  :parent term
  (let ((x1 (make-vari 1))
        (x2 (make-vari 2))
        (foo (make-name 'foo)))
    (parachute:with-shuffling
      (is eqs
          (make-appl foo foo)
          (substit x1 foo (make-appl foo x1)))
      (is eqs
          (make-appl foo (make-abst x2 (make-appl foo foo)))
          (substit x1 foo (make-appl x1 (make-abst x2 (make-appl foo x2))))))))

(parachute:define-test match-suite
  (true (pvarp #[?x]))
  (multiple-value-bind (subst win) (match1 #[x y] #[x y])
    ;; No variable
    (true win)
    (true (null subst)))
  (multiple-value-bind (subst win) (match1 #[?x y] #[x y])
    (true win)
    (is eqs (cdr (assoc '?x subst :key #'id)) #[x]))
  (multiple-value-bind (subst win) (match1 #[=> x :* (?y x)] #[=> x :* (f x)])
    (true win)
    (is eqs (cdr (assoc '?y subst :key #'id)) #[f]))
  (multiple-value-bind (subst win)
      ;; Matching a bound variable at depth 1
      (match1 #[=> x :* (=> y :* (f ?x))]
        #[=> x :* (=> y :* (f x))])
    (true win)
    (is eqs (cdr (assoc '?x subst :key #'id)) (make-vari 1))))

(parachute:define-test signature-suite
  (let* ((sig (sig:make-signature 'foo))
         (sig (sig:add-name sig 'iota #[ :* ])))
    (parachute:with-shuffling
      (true (sig:signature-p sig))
      (true (sig:find-name sig (make-name 'iota 'foo)))
      (is eqs (sig:find-name sig (make-name 'iota 'foo)) #[ :* ])))
  (let* ((sig (sig:make-signature 'foo))
         (sig (sig:add-rule sig (eval (scope '(f ?x) :lhs))
                            `(make-name '?x))))
    (true (sig:signature-p sig))
    (true (consp (sig:fetch-rules sig)))))

(parachute:define-test evaluation
  ;; Beta reduction
  (is eqs
      (make-name 'foo)
      (whnf nil (make-appl (make-abst +star+ (make-vari 0)) (make-name 'foo))))
  (is eqs
      #[=> x :star (=> y :star (y x))]
      (whnf nil #[(=> x :star x) (=> x :star (=> y :star (y x)))])))

;; (parachute:define-test infer
;;   :depends-on (evaluation)
;;   (let* ((sig (make-signature 'foo))
;;          (sig (add-sig sig 'I +star+))
;;          (idI #[=> x I x])
;;          (id-ty #[-> x I I]))
;;     (parachute:with-shuffling
;;      (finish (typecheck sig nil idI id-ty)))))

