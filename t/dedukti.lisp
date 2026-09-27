(in-package :lpmt-on-lisp/dedukti)

(defparameter *syntax-test-file*
  (uiop:subpathname (asdf:system-relative-pathname 'lpmt-on-lisp "examples/") "syntax.dk"))

(define-test dedukti)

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
