(defsystem "lambdacl"
  :description "A common lisp interpreter for lambda calculus"
  :version "0.0.1"
  :author "Gabriel Hondet"
  :license "BSD"
  :in-order-to ((test-op (test-op "lambdacl/tests")))
  :components ((:file "terms")))

(defsystem "lambdacl/tests"
  :depends-on ("lambdacl" "fiveam")
  :pathname "t/"
  :components ((:file "terms"))
  :perform (test-op (o c) (symbol-call :fiveam '#:run!)))
