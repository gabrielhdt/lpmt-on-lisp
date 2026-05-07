(defsystem "lambdacl"
  :description "A common lisp interpreter for lambda calculus"
  :version "0.0.1"
  :author "Gabriel Hondet"
  :license "BSD"
  :in-order-to ((test-op (test-op "lambdacl/tests")))
  :components
  ((:file "utilities")
   (:module "kernel"
    :depends-on ("utilities")
    :components ((:file "terms")))
   (:file "commands" :depends-on ("kernel"))))

(defsystem "lambdacl/tests"
  :depends-on ("lambdacl" "fiveam")
  :pathname "t/"
  :components ((:file "terms")
               (:file "church"))
  :perform (test-op (o c) (symbol-call :fiveam '#:run!)))
