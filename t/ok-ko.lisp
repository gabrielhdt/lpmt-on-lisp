(in-package #:ok-ko/test)

;; High level integration tests

(parachute:define-test ok
  (finish
   ;; Typing variables that occur in types. See the variable case of type
   ;; inference
   (let ((cmd:*signature* (sig:make-signature 'ok)))
     (cmd:defaxiom! set :*)
     (cmd:defaxiom! el (-> (_ set) :*))
     (cmd:defsym! appl
         (=> (s set)
             (x (el s))
             (p (-> (_ (el s)) (el s)))
             (p x))))))
