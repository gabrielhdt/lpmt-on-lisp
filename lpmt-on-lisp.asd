(defsystem "lpmt-on-lisp"
  :description "An implementation of lambdaPi calculus modulo on top of Common
Lisp"
  :version "0.1"
  :author "Gabriel Hondet"
  :depends-on ("cl-ppcre" "alexandria" "anaphora")
  :license "BSD"
  :in-order-to ((test-op (test-op "lpmt-on-lisp/tests")))
  :serial t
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
   (:module "lui"
    :depends-on ("packages" "kernel")
    :components ((:file "scope")
                 (:file "commands" :depends-on ("scope"))
                 (:file "printing")))))

(defsystem "lpmt-on-lisp/dk-compat"
  :description "A compatibility layer between Dedukti files and LPMT-on-Lisp."
  :version "0.1"
  :author "Gabriel Hondet"
  :license "BSD"
  :depends-on ("cl-ppcre" "cl-lex" "yacc" "lpmt-on-lisp" "unix-opts")
  :components
  ((:module "dk-compat"
    :serial t
    :components
    ((:file "packages")
     (:file "dk-parser")
     (:file "cli")))))

(defsystem "lpmt-on-lisp/tests"
  :depends-on ("lpmt-on-lisp" "parachute")
  :pathname "t/"
  :serial t
  :components ((:file "packages")
               (:file "kernel")
               (:file "commands")
               (:file "computation")
               (:file "patterns"))
  :perform (test-op
            (o c)
            (symbol-call :parachute :test
                         '(:kernel/tests
                           :commands/tests
                           :miscellaneous/tests))))
