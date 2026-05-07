(in-package :common-lisp-user)

(defpackage :dk-parser
  (:documentation "Provide a parser that transform Dedukti entries to Lisp
forms.")
  (:use #:cl #:lpmt-on-lisp.utilities)
  (:export #:dk-parse #:dk-term-parse))

(defpackage :cli
  (:use #:cl)
  (:export #:toplevel))
