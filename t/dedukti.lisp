(in-package :lpmt-on-lisp/dedukti)

(defparameter *syntax-test-file*
  (uiop:subpathname (asdf:system-relative-pathname 'lpmt-on-lisp "examples/") "syntax.dk"))

(define-test parse-completeness
  (finish (dk:parse *syntax-test-file*)))

(define-test scope-completeness
  :depends-on (parse-completeness)
  (let ((ast (dk:parse *syntax-test-file*))
        (env0 (dk:make-env)))
    (finish (dk:scope env0 ast))
    (isnt equalp env0 (dk:make-env)
          "Scoping has mutated environment ~a" env0)))
