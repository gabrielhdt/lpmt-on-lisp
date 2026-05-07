(require :lpmt-on-lisp)

(use-package :commands)

;; Typing variables that occur in types. See the variable case of type inference

(defaxiom! set :*)
(defaxiom! el (-> (_ set) :*))
(defsym! appl (=> (s set)
                  (x (el s))
                  (p (-> (_ (el s)) (el s)))
                  (p x)))
