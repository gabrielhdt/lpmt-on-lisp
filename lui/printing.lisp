(in-package :printing)

(defmethod print-object ((te prod) stream)
  (format stream "(-> _ ~a ~a)" (prod-domain te) (prod-range te)))

(defmethod print-object ((te abst) stream)
  (format stream "(=> _ ~a ~a)" (abst-domain te) (abst-body te)))

(defmethod print-object ((te appl) stream)
  (destructuring-appl (op args) te
   (format stream "(~a ~{~a~^ ~})" op args)))
