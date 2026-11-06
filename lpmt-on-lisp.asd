(defsystem "lpmt-on-lisp"
  :description "An implementation of lambdaPi calculus modulo on top of Common
Lisp"
  :version "0.2"
  :author "Gabriel Hondet"
  :depends-on ("alexandria" "split-sequence" "cl-ppcre" "yacc")
  :license "BSD"
  :in-order-to ((test-op (test-op "lpmt-on-lisp/test")))
  :serial t
  :components
  ((:file "packages")
   (:file "utilities")
   (:file "yacc-ext")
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
                 (:file "printing")))
   (:module "dk"
    :depends-on ("yacc-ext" "packages" "kernel")
    :components ((:file "dk-lexer")
                 (:file "dk-parser" :depends-on ("dk-lexer"))
                 (:file "dk-syntax")
                 (:file "dk-scope" :depends-on ("dk-syntax"))
                 (:file "dk-compile" :depends-on ("dk-syntax"))))))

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
               (:file "patterns")
               (:file "dedukti"))
  :perform (test-op (o c)
                    (symbol-call :parachute :test
                                 '(:kernel/test
                                   :scope/test
                                   :commands/test
                                   :ok-ko/test
                                   :miscellaneous/test
                                   :lpmt-on-lisp/dedukti))))
