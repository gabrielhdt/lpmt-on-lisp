(in-package :lpmt-on-lisp/test)

(define-test dk-scope-commands
  (let* ((env0 (dk:make-env))
         (scmd (dk:scope
                env0
                (dk:make-dk-declaration :name "Nat"
                                        :type (dk:make-dk-type)))))
    ;; The output of the scoper is a scoped command
    (of-type dk:dk-declaration scmd)
    (true (lpmt-on-lisp.terms:termp (dk:dk-declaration-type scmd))
          "Terms are scoped")
    ;; It's not clear yet what the name should be
    (isnt equalp env0 (dk:make-env)
          "Scoping mutates the environment in-place")))
