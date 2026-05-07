(defsystem "lpmt-on-lisp"
  :description "An implementation of lambdaPi calculus modulo on top of Common
Lisp"
  :version "0.2"
  :author "Gabriel Hondet"
  :depends-on ("alexandria" "cl-ppcre")
  :license "BSD"
  :in-order-to ((test-op (test-op "lpmt-on-lisp/test")))
  :serial t
  :components
  ((:file "packages")
   (:file "utilities")
   (:module "kernel"
    :depends-on ("packages" "utilities")
    :components ((:file "terms")
                 (:file "term-utils")
                 (:file "signature" :depends-on ("terms" "term-utils"))
                 (:file "evaluation" :depends-on ("terms" "term-utils" "signature"))
                 (:file "typing"
                  :depends-on ("terms" "signature" "evaluation"))))
   (:module "lui"
    :depends-on ("packages" "kernel")
    :components ((:file "scope")
                 (:file "commands" :depends-on ("scope"))
                 (:file "printing")))))

(defsystem "lpmt-on-lisp/dk-compat"
  :description "A compatibility layer between Dedukti files and LPMT-on-Lisp."
  :version "0.2"
  :author "Gabriel Hondet"
  :license "BSD"
  :depends-on ("cl-lex" "yacc" "lpmt-on-lisp" "unix-opts" "split-sequence")
  :components
  ((:module "dk-compat"
    :serial t
    :components
    ((:file "packages")
     (:file "dk-parser")
     (:file "cli")))))

(defsystem "lpmt-on-lisp/test"
  :depends-on ("lpmt-on-lisp" "parachute")
  :pathname "t/"
  :serial t
  :components ((:file "packages")
               (:file "kernel")
               (:file "scoping")
               (:file "commands")
               (:file "ok-ko")
               (:file "computation")
               (:file "patterns"))
  :perform (test-op (o c)
                    (symbol-call :parachute :test
                                 '(:kernel/test
                                   :scope/test
                                   :commands/test
                                   :ok-ko/test
                                   :miscellaneous/test))))
