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
        (x2 (make-vari 2)))
    (parachute:with-shuffling
      (is eqs
          #%(foo foo)
          (substit x1 #%foo (make-appl #%foo x1)))
      (is eqs
          (make-appl #%foo (make-abst x2 (make-appl #%foo #%foo)))
          (substit x1 #%foo (make-appl x1 (make-abst x2 (make-appl #%foo x2))))))))

(parachute:define-test match-suite
  (true (pvarp #%?x))
  (multiple-value-bind (subst win) (match1 #%(x y) #%(x y))
    ;; No variable
    (true win)
    (true (null subst)))
  (multiple-value-bind (subst win) (match1 #%(?x y) #%(x y))
    (true win)
    (is eqs (cdr (assoc '?x subst :key #'id)) #%x))
  (multiple-value-bind (subst win) (match1 #%(=> x :* (?y x)) #%(=> x :* (f x)))
    (true win)
    (is eqs (cdr (assoc '?y subst :key #'id)) #%f))
  (multiple-value-bind (subst win)
      ;; Matching a bound variable at depth 1
      (match1 #%(=> x :* (=> y :* (f ?x)))
        #%(=> x :* (=> y :* (f x))))
    (true win)
    (is eqs (cdr (assoc '?x subst :key #'id)) (make-vari 1))))

(parachute:define-test signature-suite
  (let* ((sig (sig:make-signature 'foo))
         (sig (sig:add-name sig 'iota #%:* )))
    (parachute:with-shuffling
      (true (sig:signature-p sig))
      (true (sig:find-name sig (make-name 'iota 'foo)))
      (is eqs (sig:find-name sig (make-name 'iota 'foo)) #%:*)))
  (let* ((sig (sig:make-signature 'foo))
         (sig (sig:add-rule sig #%(f ?x)
                            `(make-name '?x))))
    (true (sig:signature-p sig))
    (true (consp (sig:fetch-rules sig)))))

(parachute:define-test evaluation
    ;; Beta reduction
    (let ((sig (sig:make-signature 'foo)))
      (parachute:with-shuffling
          (is eqs
              #%foo
              (whnf sig #%((=> x :* x) foo)))
        (is eqs
            #%(=> x :star (=> y :star (y x)))
            (whnf sig #%((=> x :star x) (=> x :star (=> y :star (y x))))))
        (is eqs
            #%(=> x :star (=> y :star (y x)))
            (snf sig #%((=> x :star x) (=> x :star (=> y :star (y x))))))))
  (let ((sig (sig:make-signature 'foo)))
    (setf sig (sig:add-name sig 'zero #%:*))
    (setf sig (sig:add-name sig 'succ #%(-> x :* :*)))
    (setf sig (sig:add-name sig 'id #%(-> x :* :*)))
    (setf sig (sig:add-rule sig #%(id ?x) #%?x))
    (is eqs #%zero (snf sig #%(id zero)))
    (setf sig (sig:add-rule sig #%(id (succ ?x)) #%(succ (id ?x))))
    (is eqs #%(succ (succ zero)) (snf sig #%(id (succ (succ zero))))))
  ;; (let ((sig (sig:make-signature 'foo)))
  ;;   (setf sig (sig:add-name sig 'iota #%:*))
  ;;   (setf sig (sig:add-name sig 'zero #%iota))
  ;;   (setf sig (sig:add-name sig 'succ #%(-> x iota iota)))
  ;;   (setf sig (sig:add-name sig 'even? #%(-> x iota iota)))
  ;;   (setf sig (sig:add-name sig 'odd? #%(-> x iota iota)))
  ;;   (setf sig (sig:add-rule sig #%(even? (succ ?x))
  ;;                           '(make-appl (make-name 'even?) (make-pvar '?x))))
  ;;   (setf sig (sig:add-rule sig #%(odd? (succ ?x))
  ;;                           '(make-appl (make-name 'odd?) (make-pvar '?x))))
  ;;   (setf sig (sig:add-rule sig #%(even? zero) '(make-name 'zero)))
  ;;   (is eqs #%zero (snf sig #%(even? (succ (succ (succ (succ zero)))))))
  ;;   (is eqs #%(succ zero) (snf sig #%(odd? (succ (succ (succ zero)))))))
  )

;; (parachute:define-test infer
;;   :depends-on (evaluation)
;;   (let* ((sig (make-signature 'foo))
;;          (sig (add-sig sig 'I +star+))
;;          (idI #[=> x I x])
;;          (id-ty #[-> x I I]))
;;     (parachute:with-shuffling
;;      (finish (typecheck sig nil idI id-ty)))))

