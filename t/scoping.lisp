(in-package :scope/test)

(parachute:define-test term
  (parachute:with-shuffling
      (true (starp #%:star))
    (true (starp #%:*))
    (true (namep #%foo))
    (true (namep #%|any symbol|))
    (true (applp #%(x y z)))
    (true (applp #%((x x) y (x z))))
    (true (abstp #%(=> ((x :*)) x)))
    (true (abstp #%(=> ((x :*)) (z x))))
    (true (prodp #%(-> ((x :*)) :*)))
    (true (prodp #%(-> ((x :*)) (x y z))))
    (true (prodp #%(-> ((x :*) (y :*) (z :*)) (x y z))))
    (true (starp (domain #%(=> ((x :*)) x))))
    (true (varip (body #%(=> ((x :*)) x))))
    (true (destructuring-appl (op args) #%((=> ((x :*)) x) (=> ((x :*)) x))
            (and (abstp op) (abstp (car args))
                 (starp (domain op))
                 (varip (body op)))))
    (true (starp (body #%(-> ((x :star)) :star))))))

(parachute:define-test pattern
  :compile-at :execute
  (parachute:with-shuffling
    (true (pvarp #%?x))
    (let ((patt #%(?f (?g x) ?z)))
      (true (typep patt 'pattern))
      (true (destructuring-appl (op args) patt
              (destructuring-bind (p1 p2) args
                (and (pvarp op)
                     (pvarp p2)
                     (applp p1)
                     (destructuring-appl (g x) p1
                       (pvarp g)
                       (namep (car x))))))))))
