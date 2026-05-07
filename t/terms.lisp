(defpackage :terms/tests
  (:use :cl :parachute :utilities :kernel :commands))

(in-package :terms/tests)

(define-test scope
  (true (star-p (scope :*)))
  (is equalp (scope '(:=> x :* x)) (make-abst 'star 0))
  (is equalp
      (scope '((:=> x :star x) (:=> x :star x)))
      (make-appl (make-abst 'star 0) (make-abst 'star 0))))

(define-test whnf
  :depends-on (scope)
  (is equalp
      (whnf nil (scope '((:=> x :star x)
                         (:=> x :star (:=> y :star (y x))))))
      (scope '(:=> x :star (:=> y :star (y x))))))

(define-test infer
  :depends-on (scope whnf)
  (let* ((sig (make-signature))
         (sig (add-sig sig 'I 'star))
         (idI (scope '(:=> x I x)))
         (id-ty (scope '(:-> x I I))))
    (with-shuffling
     (true (typecheck sig nil idI id-ty)))))
