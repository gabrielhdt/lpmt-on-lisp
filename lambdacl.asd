(defsystem "lambdacl"
  :description "A common lisp interpreter for lambda calculus"
  :version "0.0.1"
  :author "Gabriel Hondet"
  :license "BSD"
  :in-order-to ((test-op (test-op "lambdacl/tests")))
  :components ((:file "contexts")
               (:file "terms" :depends-on ("contexts"))
               (:file "evaluate" :depends-on ("terms" "contexts"))
               (:file "typecheck" :depends-on ("terms" "contexts" "evaluate"))))

(defsystem "lambdacl/tests"
  :depends-on ("lambdacl" "fiveam")
  :pathname "t/"
  :components ((:file "contexts")
               (:file "terms"))
  :perform (test-op (o c) (symbol-call :fiveam '#:run!)))
