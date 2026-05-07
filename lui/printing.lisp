(in-package :lpmt-on-lisp)

;; Printing functions. They're defined in the Lisp UI because they're the
;; inverse of scoping (which itself is the lisp ui)

(defparameter *ctx* nil
  "A context used to print variables appropriately.")

(defmethod print-object ((te prod) stream)
  (let ((*ctx* (cons (bound te) *ctx*)))
    (format stream "(-> ((~a ~a)) ~a)"
            (bound te) (domain te) (body te))))

(defmethod print-object ((te abst) stream)
  (let ((*ctx* (cons (bound te) *ctx*)))
    (format stream "(=> ((~a ~a)) ~a)"
            (bound te) (domain te) (body te))))

(defmethod print-object ((te appl) stream)
  (destructuring-appl (op args) te
   (format stream "(~a ~{~a~^ ~})" op args)))

(defmethod print-object ((te vari) stream)
  (if-let ((bv (nth (index te) *ctx*)))
    (princ bv stream)
    (princ (index te) stream)))

(defmethod print-object ((te pvar) stream)
  (princ #\? stream)
  (princ (id te) stream))

(defmethod print-object ((te name) stream)
  (princ (id te) stream))
