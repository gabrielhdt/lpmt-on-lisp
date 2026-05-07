(asdf:defsystem "lpmt-on-lisp"
  :description "An implementation of lambdaPi calculus modulo on top of Common
Lisp"
  :version "0.0.1"
  :author "Gabriel Hondet"
  :license "BSD"
  :in-order-to ((asdf:test-op (asdf:test-op "lpmt-on-lisp/tests")))
  :components
  ((:file "utilities")
   (:module "kernel"
    :depends-on ("utilities")
    :components ((:file "terms")
                 (:file "signature" :depends-on ("terms"))
                 (:file "matching" :depends-on ("terms"))
                 (:file "evaluation" :depends-on ("terms" "signature"))
                 (:file "typing"
                  :depends-on ("terms" "signature" "evaluation"))))
   (:file "scope" :depends-on ("kernel"))
   (:file "commands" :depends-on ("kernel" "scope"))))

(asdf:defsystem "lpmt-on-lisp/tests"
  :depends-on ("lpmt-on-lisp" "parachute")
  :pathname "t/"
  :components ((:file "terms")
               (:file "matching")
               (:file "signature")
               (:file "commands"))
  :perform (asdf:test-op
            (op c)
            (uiop:symbol-call :parachute :test
                              '(:terms/tests
                                :matching/tests
                                :signature/tests
                                :commands/tests))))
