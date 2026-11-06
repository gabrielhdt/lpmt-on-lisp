(in-package :lpmt-on-lisp/dedukti)

(defun ar (dom ran)
  (dk-ast:make-arrow :domain dom :range ran))

(defun ap (f x)
  (dk-ast:make-appl :head f :operand x))

(defun nm (s)
  (dk-ast:make-name s))

(defparameter *syntax-test-file*
  (uiop:subpathname (asdf:system-relative-pathname 'lpmt-on-lisp "examples/") "syntax.dk"))

(defparameter *empty-file*
  (uiop:subpathname (asdf:system-relative-pathname 'lpmt-on-lisp "examples/") "empty.dk"))

(define-test dedukti)

(define-test (dedukti parsing)
  (is dk-ast:eq
      (list (dk-ast:make-declaration :name "Nat" :type (dk-ast:make-type)))
      (dk:parse "Nat: Type.")
      "Parsing declaration of a type.")
  (is dk-ast:eq
      (list (dk-ast:make-declaration :modifiers (list :def)
                                     :name "plus"
                                     :type (ar (nm "Nat") (ar (nm "Nat") (nm "Nat")))))
      (dk:parse "def plus: Nat -> Nat -> Nat.")
      "Define-able declaration (decl with def keyword)")
  (is dk-ast:eq
      (list (list (dk-ast:make-rewrite-rule :context (list "n")
                                            :lhs (ap (ap (nm "plus") (nm "zero")) (nm "n"))
                                            :rhs (nm "n"))))
      (dk:parse "[ n ] plus zero n --> n.")
      "Rewrite rule")
  (is dk-ast:eq
      (list (list (dk-ast:make-rewrite-rule :context nil
                                            :lhs (ap (ap (nm "mult") (nm "zero"))
                                                     (dk-ast:make-joker))
                                            :rhs (nm "zero"))))
      (dk:parse "[] mult zero _ --> zero.")
      "Rewrite rule with joker")
  (is dk-ast:eq
      (list (dk-ast:make-definition :modifiers (list :def)
                                    :name "one"
                                    :type (nm "Nat")
                                    :term (ap (nm "succ") (nm "zero"))))
      (dk:parse "def one : Nat := succ zero.")
      "Typed definition")
  (is dk-ast:eq
      (list (dk-ast:make-definition :modifiers (list :def)
                                    :name "two"
                                    :term (ap (nm "succ") (nm "one"))))
      (dk:parse "def two := succ one.")
      "Untyped definition")
  (is dk-ast:eq
      (list (dk-ast:make-declaration :name "the number zero"
                                     :type (nm "Nat")))
      (dk:parse "{|the number zero|}: Nat.")
      "Moustache identifier")
  (is dk-ast:eq
      (list (list (dk-ast:make-rewrite-rule :context (list (cons "n" (nm "Nat")))
                                            :lhs (ap (ap (nm "mult") (nm "n")) (nm "zero"))
                                            :rhs (nm "zero"))))
      (dk:parse "[n: Nat] mult n zero --> zero.")
      "Rewrite rule with typed context")
  (is dk-ast:eq
      (list (dk-ast:make-require "foo"))
      (dk:parse "#REQUIRE foo.")
      "Module requirement")
  (is dk-ast:eq
      (list (dk-ast:make-check-eq :left (nm "x") :right (nm "y")))
      (dk:parse "#ASSERT x == y."))
  (is dk-ast:eq
      (list (dk-ast:make-check-eq :negative t :left (nm "x") :right (nm "y")))
      (dk:parse "#ASSERTNOT x == y."))
  (is dk-ast:eq
      (list (dk-ast:make-check-type :term (nm "x") :type (nm "Nat")))
      (dk:parse "#ASSERT x : Nat."))
  (is dk-ast:eq
      (list (dk-ast:make-check-type :negative t :term (nm "x") :type (nm "Nat")))
      (dk:parse "#ASSERTNOT x : Nat."))
  (is dk-ast:eq
      (list (dk-ast:make-eval (dk-ast:make-lambda :var "x"
                                                  :body (nm "x"))
                              :steps 3
                              :strat :whnf))
      (dk:parse "#EVAL[3, WHNF] x => x."))
  (is dk-ast:eq
      (list (dk-ast:make-infer (dk-ast:make-lambda :var "x"
                                                   :domain (nm "Nat")
                                                   :body (nm "x"))))
      (dk:parse "#INFER x : Nat => x."))
  (is dk-ast:eq
      (list (dk-ast:make-print (nm "zero")))
      (dk:parse "#PRINT zero.")))

(define-test (dedukti scoping)
  (is dk-ast:eq
      (lpmt-on-lisp.terms:make-abst* lpmt-on-lisp.terms:+star+ (lambda (x) x))
      (dk:scope (dk:make-env) (dk-ast:make-lambda :var "x"
                                                  :domain (dk-ast:make-type)
                                                  :body (dk-ast:make-name "x"))))
  (is dk-ast:eq
      (lpmt-on-lisp.terms:make-prod* lpmt-on-lisp.terms:+star+ (lambda (x) x))
      (dk:scope (dk:make-env) (dk-ast:make-arrow :var "x"
                                                 :domain (dk-ast:make-type)
                                                 :range (dk-ast:make-name "x")))))

(define-test parse-completeness
  :parent dedukti
  (finish (dk:parse *empty-file*))
  (finish (dk:parse *syntax-test-file*))
  (let ((ast (dk:parse *syntax-test-file*)))
    (true (every (lambda (cmd)
                   (or (and (listp cmd)
                            (every #'dk-ast:command-p cmd))
                       (dk-ast:command-p cmd)))
                 ast))))

(define-test (dedukti scope-completeness)
  :depends-on (parse-completeness)
  (let ((ast (dk:parse *syntax-test-file*))
        (env0 (dk:add-search-path (dk:make-env)
                                  (asdf:system-relative-pathname 'lpmt-on-lisp "examples/"))))
    ;; TODO Add search path here with dk-scope:add-search-path
    (finish (dk:scope env0 ast))
    (isnt equalp env0 (dk:make-env)
          "Scoping has mutated environment ~a" env0)))

(define-test (dedukti compile-completeness)
  :depends-on (scope-completeness)
  (let* ((ast (dk:parse *syntax-test-file*))
         (env0 (dk:add-search-path (dk:make-env)
                                   (asdf:system-relative-pathname 'lpmt-on-lisp "examples/")))
         (ast-scoped (dk:scope env0 ast))
         (sign (lpmt-on-lisp.signature:make-signature 'syntax)))
    (finish (dk:compile sign ast-scoped))))
