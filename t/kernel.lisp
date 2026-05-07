(in-package :kernel/tests)

;; Ensure that scoping works well

(define-test scoping
  (with-shuffling
    (true (star-p #[:star]))
    (is equalp #[=> x :* x] (make-abst :star 0))
    (is equalp
        #[(=> x :star x) (=> x :star x)]
        (make-appl (make-abst :star 0) (make-abst :star 0)))
    (is equalp #[-> x :star :star] (make-prod :star :star))))

(define-test evaluation
  :depends-on (scoping)
  (is equalp
      (whnf nil #[(=> x :star x) (=> x :star (=> y :star (y x)))])
      #[=> x :star (=> y :star (y x))]))

(define-test basics
  (true (signature-p (make-signature))))

(define-test infer
  :depends-on (scoping evaluation)
  (let* ((sig (make-signature))
         (sig (add-sig sig 'I :star))
         (idI #[=> x I x])
         (id-ty #[-> x I I]))
    (with-shuffling
     (finish (typecheck sig nil idI id-ty)))))

(define-test match
  (multiple-value-bind (b win) (match '(x y) '(x y))
    (true win)
    (true (null b)))
  (multiple-value-bind (b win) (match (make-appl '?x 'y) (make-appl 'x 'y))
    (true win)
    (is eql (cdr (assoc '?x b)) 'x)))

(define-test vars
  (true (null (set-difference (vars-in '(?x (?y ?z) ?z)) '(?x ?z ?y)))))
