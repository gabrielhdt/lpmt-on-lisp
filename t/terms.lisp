(defpackage :terms/tests
  (:use :cl :parachute :utilities :kernel :commands))

(in-package :terms/tests)

(define-test scope
  (with-shuffling
    (true (star-p #[:*]))
    (is equalp (scope '(=> x :* x)) (make-abst 'star 0))
    (is equalp (scope '(=> x :* x)) #[ => x :* x])
    (is equalp
        (scope '((=> x :star x) (=> x :star x)))
        (make-appl (make-abst 'star 0) (make-abst 'star 0)))))

(define-test whnf
  :depends-on (scope)
  (is equalp
      (whnf nil #[(=> x :star x) (=> x :star (=> y :star (y x)))])
      #[=> x :star (=> y :star (y x))]))

(define-test infer
  :depends-on (scope whnf)
  (let* ((sig (make-signature))
         (sig (add-sig sig 'I 'star))
         (idI #[=> x I x])
         (id-ty #[-> x I I]))
    (with-shuffling
     (true (typecheck sig nil idI id-ty)))))
