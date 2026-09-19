(in-package #:ok-ko/test)

;; High level integration tests

(defparameter *examples-dir*
  (asdf:system-relative-pathname 'lpmt-on-lisp "examples/"))

(defun example-path (filename)
  "Return the path to the example file whose basename is FILENAME."
  (uiop:subpathname *examples-dir* filename ))

(parachute:define-test ok
  (finish
   ;; Typing variables that occur in types. See the variable case of type
   ;; inference
   (let ((lol:*signature* (sig:make-signature 'ok)))
     (lol:defaxiom! set :*)
     (lol:defaxiom! el (-> ((_ set)) :*))
     (lol:defsym! appl
         (=> ((s set)
              (x (el s))
              (p (-> ((_ (el s))) (el s))))
             (p x)))))
  (finish
   (progn
     (lol:reset)
     (lpmt-on-lisp.dk:parse (example-path "syntax.dk"))))
  (finish
   (progn
     (lol:reset)
     (let ((ast (lpmt-on-lisp.dk:parse (example-path "declaration.dk"))))
       (lpmt-on-lisp.dk::scope
        (lpmt-on-lisp.dk::make-env :bound nil
                                   :signature lol:*signature*)
        ast))))
  (finish
   (progn
     (lol:reset)
     (let ((ast (lpmt-on-lisp.dk:parse (example-path "syntax.dk"))))
       (lpmt-on-lisp.dk::scope
        (lpmt-on-lisp.dk::make-env :bound nil
                                   :signature lol:*signature*)
        ast)))))

