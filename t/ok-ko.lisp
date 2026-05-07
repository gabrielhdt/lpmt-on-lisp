(in-package #:ok-ko/test)

;; High level integration tests

(parachute:define-test ok
  (finish
   ;; Typing variables that occur in types. See the variable case of type
   ;; inference
   (let ((lol:*signature* (sig:make-signature 'ok)))
     (lol:defaxiom! set :*)
     (lol:defaxiom! el (-> ((_ set)) :*))
     (lol:defsym! appl
         (=> ((s set)
              (x (el s))
              (p (-> ((_ (el s))) (el s))))
             (p x))))))
