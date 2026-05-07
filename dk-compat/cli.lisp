(in-package :cli)

(opts:define-opts
  (:name :module
   :description "Provide a module name where entries provided on standard input
will be defined."
   :short #\m
   :arg-parser #'identity
   :long "module")
  (:name :preamble
   :description "Print a preamble at the top of the output to load the libraries
required to type check it."
   :short #\p
   :long "preamble")
  (:name :help
   :description "Print this help text"
   :short #\h
   :long "help"))

(defmacro when-option ((options opt) &body body)
  `(let ((it (getf ,options ,opt)))
     (when it
       ,@body)))

(defun toplevel ()
  (multiple-value-bind (options free-args)
      (opts:get-opts (uiop:command-line-arguments))
    (declare (ignore free-args))
    (handler-case
        (progn
          (when-option (options :help)
            (opts:describe
             :prefix "dk2lisp: convert Dedukti entries given on standard input to Lisp forms"
             :usage-of "dk2lisp")
            (uiop:quit))
          (when-option (options :preamble)
            (print `(require :lpmt-on-lisp)))
          (when-option (options :module)
            (print `(defpackage ,it (:use #:common-lisp)))
            (print `(in-package ,it)))
          (dolist (ex (dk-parser:dk-parse))
            (print ex))
          (terpri)
          (uiop:quit))
      (sb-sys:interactive-interrupt () (uiop:quit 130)))))
