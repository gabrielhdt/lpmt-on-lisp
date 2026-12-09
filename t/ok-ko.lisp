(in-package #:ok-ko/test)

;; High level integration tests

(defparameter *examples-dir*
  (asdf:system-relative-pathname 'lpmt-on-lisp "examples/"))

(defun example-path (filename)
  "Return the path to the example file whose basename is FILENAME."
  (uiop:subpathname *examples-dir* filename ))

(parachute:define-test ok
  :fix (lol:*env*)
  (finish (lol:decaxiom! set :*)))

