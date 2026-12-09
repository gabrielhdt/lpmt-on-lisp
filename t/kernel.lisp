(in-package :kernel/test)

(parachute:define-test term)

(parachute:define-test constructor
  :parent term
  (true (varip (make-vari 0)))
  (true (funidp (make-funid 'foo 'bar)))
  (true (and (sortp +star+) (starp +star+)))
  (true (sortp +box+))
  (true (applp (make-appl (make-vari 0) (make-vari 0)))))

(parachute:define-test syntactic-equality
  :parent term
  (is eqs (make-vari 0) (make-vari 0))
  (is eqs (make-vari 0) (make-vari 0))
  (isnt eqs (make-vari 0) (make-vari 1))
  (isnt eqs (make-vari 0) (make-vari 1))
  (isnt eqs (make-funid  'foo 'bar) (make-funid 'foo 'bar))
  (let ((f (make-funid 'foo 'baz)))
    (is eqs f f))
  (is eqs
      (make-appl (make-vari 0) (make-vari 2))
      (make-appl (make-vari 0) (make-vari 2)))
  (is eqs
      (make-abst "x" +star+ (make-vari 0))
      (make-abst "x" +star+ (make-vari 0)))
  (parachute:define-test binder-construction
      (is eqs
          (make-abst "x" nil (make-abst "y" nil (make-appl (make-vari 1) (make-vari 0))))
          (make-abst* nil (lambda (x)
                            (make-abst* nil (lambda (y)
                                              (make-appl x y))))))))

(parachute:define-test substitution
  :parent syntactic-equality
  (let ((x1 (make-vari 2))
        (f (make-funid 'none 'f))
        (a (make-funid 'none 'a)))
    (parachute:with-shuffling
        (is eqs
            (make-appl f a)
            (substit x1 a (make-appl f x1)))
      (is eqs
          (make-abst* nil (lambda (y)
                            (make-appl x1 y)))
          (substit x1 f
                   (make-abst* nil (lambda (y)
                                     (make-appl x1 y))))))))

(parachute:define-test match-suite
  :parent (syntactic-equality substitution)
  (let ((f (make-funid 'foo 'f))
        (a (make-funid 'foo 'a)))
    (true (pvarp (make-pvar)))
    (multiple-value-bind (subst win) (match1 (make-appl f a) (make-appl f a))
      ;; No variable
      (true win)
      (true (null subst)))
    (multiple-value-bind (subst win) (match1 (make-appl (make-pvar 'x) a)
                                             (make-appl f a))
      (true win)
      (is eqs (cdr (assoc 'x subst :key #'id)) f))
    (multiple-value-bind (subst win)
        (match1 (make-abst* +star+ (lambda (x)
                                     (make-appl (make-pvar 'p) x)))
                (make-abst* +star+ (lambda (x)
                                     (make-appl f x))))
      (true win)
      (is eqs f (cdr (assoc 'p subst :key #'id))))
    (multiple-value-bind (subst win)
        ;; Matching a bound variable at depth 1
        (match1 (make-abst* +star+
                            (lambda (x)
                              (declare (ignore x))
                              (make-abst* +star+
                                          (lambda (y)
                                            (declare (ignore y))
                                            (make-appl f (make-pvar 'x))))))
                (make-abst* +star+
                            (lambda (x)
                              (declare (ignore x))
                              (make-abst* +star+
                                          (lambda (y)
                                            (make-appl f y))))))
      (true win)
      (is eqs (make-vari 0) (cdr (assoc 'x subst :key #'id))))))

(parachute:define-test beta
  :parent match-suite
  ;; Beta reduction
  (let ((sig (sig:make-signature 'foo))
        (f (make-funid 'foo 'f)))
    (setf sig (sig:add-fun sig f
                           (make-prod* +star+ (lambda (x)
                                                (declare (ignore x))
                                                +star+))))
    (parachute:with-shuffling
      (is eqs
          f
          (beta (make-abst* +star+ (lambda (x) x)) f)
          "β reduction: (λx.x)f → f")
      (is eqs
          (make-abst* nil (lambda (y)
                            (make-appl f y)))
          (beta (make-abst* nil (lambda (g)
                                   (make-abst* nil (lambda (y)
                                                     (make-appl g y)))))
                f)
          "(λg.λy.(g y))f → λy.(f y)")
      (is eqs
          (make-abst* +star+ (lambda (x)
                               (make-abst* +star+ (lambda (y)
                                                    (make-appl y x)))))
          (beta (make-abst* +star+ #'identity)
                (make-abst*
                 +star+
                 (lambda (x)
                   (make-abst*
                    +star+
                    (lambda (y)
                      (make-appl y x))))))
          "((λx.x) (λxy.yx)) → λxy.yx"))))

(parachute:define-test rewriting
  :parent match-suite
  (let ((sig (sig:make-signature 'foo))
        (zero (make-funid 'foo 'zero))
        (succ (make-funid 'foo 'succ))
        (id (make-funid 'foo 'id)))
    (setf sig (sig:add-fun sig zero +star+))
    (setf sig (sig:add-fun sig succ
                           (make-prod* +star+ (lambda (x)
                                                (declare (ignore x))
                                                +star+))))
    (setf sig (sig:add-fun sig id +star+))
    (setf sig (sig:add-rule sig
                            (make-appl id (make-pvar 'x))
                            (make-pvar 'x)))
    (is eqs zero (snf sig (make-appl id zero))))
  (parachute:define-test even-odd
      (let* ((sig (sig:make-signature 'foo))
             (iota (make-funid 'foo 'iota))
             (zero (make-funid 'foo 'zero))
             (succ (make-funid 'foo 'succ))
             (one (make-appl succ zero))
             (two (make-appl succ one))
             (three (make-appl succ two))
             (four (make-appl succ three))
             (even? (make-funid 'foo 'even))
             (odd? (make-funid 'foo 'odd))
             (i->i (make-prod* iota (lambda (x)
                                      (declare (ignore x))
                                      iota)))
             (bool (make-funid 'foo 'bool))
             (tru (make-funid 'foo 'tru))
             (fal (make-funid 'foo 'fal))
             (i->b (make-prod* iota (lambda (x)
                                      (declare (ignore x))
                                      bool))))
        (setf sig (sig:add-fun sig iota +star+)
              sig (sig:add-fun sig zero iota)
              sig (sig:add-fun sig succ i->i)
              sig (sig:add-fun sig tru bool)
              sig (sig:add-fun sig fal bool)
              sig (sig:add-fun sig even? i->b)
              sig (sig:add-fun sig odd? i->b)
              sig (sig:add-rule sig
                                (make-appl odd? (make-appl succ (make-pvar 'x)))
                                (make-appl even? (make-pvar 'x)))
              sig (sig:add-rule sig (make-appl odd? zero) fal)
              sig (sig:add-rule
                   sig
                   (make-appl even? (make-appl succ (make-pvar 'x)))
                   (make-appl odd? (make-pvar 'x)))
              sig (sig:add-rule sig (make-appl even? zero) tru))
        (is eqs tru (snf sig (make-appl even? four)))
        (is eqs fal (snf sig (make-appl even? three)))
        (is eqs tru (snf sig (make-appl odd? three)))
        (is eqs fal (snf sig (make-appl odd? four))))))

(parachute:define-test infer
  :depends-on (beta rewriting)
  (let* ((sig (sig:make-signature 'foo))
         (i (make-funid 'foo 'I))
         (sig (sig:add-fun sig i +star+))
         (idI (make-abst* i #'identity))
         (id-ty (make-prod* i (lambda (x)
                                (declare (ignore x))
                                i))))
    (parachute:with-shuffling
        (finish (typecheck sig nil idI id-ty)))))
