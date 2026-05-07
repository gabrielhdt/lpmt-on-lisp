(in-package #:ok-ko/test)

(defparameter *ok* (directory "t/ok/*.lisp")
  "Lisp files containing theories that should typecheck. Path relative to the
ASDF file.")

(parachute:define-test ok
  (finish
   (dolist (f *ok*)
     (let ((commands:*signature* (sig:make-signature 'ok)))
       (load f)))))
