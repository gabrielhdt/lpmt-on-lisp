(defpackage :terms-test
  (:use :cl :5am :utilities :kernel :commands))

(in-package :terms-test)

(test scope
  (is (equalp (scope '(:=> x :* x))
              (make-abst 'star 0)))
  (is (equalp (scope '((:=> x :star x) (:=> x :star x)))
              (make-appl (make-abst 'star 0) (make-abst 'star 0)))))

(test whnf
  (is (equalp (whnf nil (scope '((:=> x :star x)
                                 (:=> x :star (:=> y :star (y x))))))
              (scope '(:=> x :star (:=> y :star (y x)))))))

(test infer
  (let* ((sig nil)
         (sig (add-sig sig 'I 'star))
         (idI (scope '(:=> x I x)))
         (id-ty (scope '(:-> x I I))))
    (is (typecheck sig nil idI id-ty))))
