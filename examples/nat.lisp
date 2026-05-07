(require :lpmt-on-lisp)

(use-package :lpmt-on-lisp)

(defaxiom! nat :*)
(defaxiom! succ (-> x nat nat))
(defaxiom! |0| nat)

(defsym! |1| (succ |0|))
(defsym! |2| (succ |1|))
(defsym! |3| (succ |2|))
(defsym! |4| (succ |3|))
(defsym! |5| (succ |4|))
(defsym! |6| (succ |5|))
(defsym! |7| (succ |6|))
(defsym! |8| (succ |7|))
(defsym! |9| (succ |8|))

(defaxiom! add (-> x nat (-> x nat nat)))
(defrules! ()
  ((add |0| ?x) ?x)
  ((add (succ ?x) ?y) (succ (add ?x ?y))))

(defaxiom! mul (-> x nat (-> x nat nat)))
(defrules! ()
  ((mul |0| ?x) |0|)
  ((mul (succ ?x) ?y) (add ?y (mul ?x ?y))))

(defaxiom! exp (-> x nat (-> x nat nat)))
(defrules! ()
  ((exp |0| ?x) |1|)
  ((exp (succ ?x) ?y) (mul ?y (exp ?x ?y))))

(defaxiom! factorial (-> x nat nat))
(defrules! ()
  ((factorial |0|) |1|)
  ((factorial (succ ?n)) (mul (succ ?n) (factorial ?n))))

(defaxiom! fibonacci (-> x nat nat))
(defrules! ()
  ((fibonacci |0|) |0|)
  ((fibonacci (succ |0|)) |1|)
  ((fibonacci (succ (succ ?n))) (add (fibonacci (succ ?n)) (fibonacci ?n))))
