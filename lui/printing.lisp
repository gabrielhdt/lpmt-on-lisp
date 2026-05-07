(in-package :lpmt-on-lisp.printing)

(defmethod print-object ((te prod) stream)
  (format stream "(-> _ ~a ~a)" (domain te) (body te)))

(defmethod print-object ((te abst) stream)
  (format stream "(=> _ ~a ~a)" (domain te) (body te)))

(defmethod print-object ((te appl) stream)
  (destructuring-appl (op args) te
   (format stream "@(~a, ~{~a~^ ~})" op args)))

(defmethod print-object ((te vari) stream)
  (princ (index te) stream))

(defmethod print-object ((te pvar) stream)
  (princ #\? stream)
  (princ (id te) stream))

(defmethod print-object ((te name) stream)
  (princ (id te) stream))
