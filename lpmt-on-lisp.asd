(defsystem "lpmt-on-lisp"
  :description "An implementation of lambdaPi calculus modulo on top of Common
Lisp"
  :version "0.0.1"
  :author "Gabriel Hondet"
  :license "BSD"
  :in-order-to ((test-op (test-op "lpmt-on-lisp/tests")))
  :components
  ((:file "utilities")
   (:module "kernel"
    :depends-on ("utilities")
    :components ((:file "terms")
                 (:file "signature" :depends-on ("terms"))
                 (:file "evaluation" :depends-on ("terms" "signature"))
                 (:file "typing"
                  :depends-on ("terms" "signature" "evaluation"))))
   (:file "commands" :depends-on ("kernel"))))

(defsystem "lpmt-on-lisp/tests"
  :depends-on ("lpmt-on-lisp" "fiveam")
  :pathname "t/"
  :components ((:file "terms")
               (:file "commands"))
  :perform (test-op (o c) (symbol-call :fiveam '#:run!)))
