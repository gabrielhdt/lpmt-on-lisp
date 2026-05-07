(in-package #:ok-ko/test)

;; High level integration tests

(parachute:define-test ok
  (finish
   ;; Typing variables that occur in types. See the variable case of type
   ;; inference
   (let ((commands:*signature* (signature:make-signature 'ok)))
     (commands:defaxiom! set :*)
     (commands:defaxiom! el (-> (_ set) :*))
     (commands:defsym! appl
         (=> (s set)
             (x (el s))
             (p (-> (_ (el s)) (el s)))
             (p x))))))
