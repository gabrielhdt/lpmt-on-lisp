(asdf:defsystem "lpmt-on-lisp"
  :description "An implementation of lambdaPi calculus modulo on top of Common
Lisp"
  :version "0.1"
  :author "Gabriel Hondet"
  :license "BSD"
  :in-order-to ((asdf:test-op (asdf:test-op "lpmt-on-lisp/tests")))
  :components
  ((:file "packages")
   (:file "utilities" :depends-on ("packages"))
   (:module "kernel"
    :depends-on ("packages" "utilities")
    :components ((:file "terms")
                 (:file "signature" :depends-on ("terms"))
                 (:file "matching" :depends-on ("terms"))
                 (:file "evaluation" :depends-on ("terms" "signature"))
                 (:file "typing"
                  :depends-on ("terms" "signature" "evaluation"))))
   (:file "scope" :depends-on ("packages" "kernel"))
   (:file "commands" :depends-on ("packages" "kernel" "scope"))))

(asdf:defsystem "lpmt-on-lisp/cli"
  :description "A command line application to check LPMT specifications in
Dedukti or in Lisp."
  :version "0.1"
  :author "Gabriel Hondet"
  :license "BSD"
  :depends-on ("esrap" "lpmt-on-lisp" "unix-opts")
  :components
  ((:module "cli"
    :serial t
    :components
    ((:file "packages")
     (:file "lisp-of-dk")
     (:file "main")))))

(asdf:defsystem "lpmt-on-lisp/tests"
  :depends-on ("lpmt-on-lisp" "parachute")
  :pathname "t/"
	:serial t
  :components ((:file "packages")
	             (:file "terms")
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
