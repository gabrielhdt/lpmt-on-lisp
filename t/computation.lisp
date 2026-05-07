(in-package :miscellaneous/test)

(defun iterate (n f x)
  "Return the N-times application of F to X."
  (if (= 0 n) x (iterate (1- n) f (make-appl f x))))

(defun tri (n) (/ (* n (+ n 1)) 2))

;; (parachute:define-test iterate
;;   (is equalp (make-appl 'f (make-appl 'f 'x)) (iterate 2 'f 'x)))

;; (parachute:define-test triangle
;;   (let ((sig (make-signature 'triangle)))
;;     (defaxiom! Nat :* sig)
;;     (defaxiom! zero Nat sig)
;;     (defaxiom! succ (-> x Nat Nat) sig)

;;     (defaxiom! +u (-> x Nat Nat) sig)
;;     (defrule! (+u zero ?m) ?m sig)
;;     (defrule! (+u (succ ?n) ?m) (succ (+u ?n ?m)) sig)

;;     (defaxiom! triangle (-> x Nat Nat) sig)
;;     (defrule! (triangle zero) zero sig)
;;     (defrule! (triangle (succ ?n)) (+u (succ ?n) (triangle ?n)) sig)
;;     (parachute:with-shuffling
;;       (is equalp #[zero] (whnf sig #[triangle zero]))
;;       (is equalp
;;           (iterate (tri 2) 'succ 'zero)
;;           (snf sig (make-appl 'triangle (iterate 2 'succ 'zero))))
;;       (is equalp
;;           (iterate (tri 110) 'succ 'zero)
;;           (snf sig (make-appl 'triangle (iterate 110 'succ 'zero)))))))
