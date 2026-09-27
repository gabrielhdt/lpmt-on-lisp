(in-package :lpmt-on-lisp/dedukti)

(defun ar (dom ran)
  (dk-ast:make-arrow :domain dom :range ran))

(defun ap (f x)
  (dk-ast:make-appl :head f :operand x))

(defun nm (s)
  (dk-ast:make-name s))

(defparameter *syntax-test-file*
  (uiop:subpathname (asdf:system-relative-pathname 'lpmt-on-lisp "examples/") "syntax.dk"))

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
      (dk:parse "def plus: Nat -> Nat -> Nat."))
  (is dk-ast:eq
      (list (list (dk-ast:make-rewrite-rule :context (list "n")
                                            :lhs (ap (ap (nm "plus") (nm "zero")) (nm "n"))
                                            :rhs (nm "n"))))
      (dk:parse "[ n ] plus zero n --> n.")))

(define-test parse-completeness
  :parent dedukti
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
        (env0 (dk:make-env)))
    (finish (dk:scope env0 ast))
    (isnt equalp env0 (dk:make-env)
          "Scoping has mutated environment ~a" env0)))
