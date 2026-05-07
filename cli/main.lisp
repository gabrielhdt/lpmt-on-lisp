(defpackage :cli
  (:use :cl)
  (:export :toplevel))

(in-package :cli)

;; TODO error management: provide an `abort' restart
(defun toplevel ()
  ;; use (uiop:command-line-arguments)
  ;; For the moment we only process dedukti from stdin
  (dolist (e (dkc:process))
    (if (null (eval e)) (error "Failure on [~a]." e)))
  (format t "Success.~%")
  (uiop:quit))
