(in-package :lpmt-on-lisp.terms)

(export '(ttrav tmap-atomos atmap-atomos pvars-in))

(defun ttrav (rec-binder rec-appl &optional (base #'identity))
  "Returns a function that traverses its term given as first argument. The
function REC-BINDER takes the current subterm as first argument."
  (labels ((self (te)
             (cond
               ((atomosp te)
                (if (functionp base)
                    (funcall base te)
                    base))
               ((binderp te)
                (funcall rec-binder
                         te (bound te)
                         (self (domain te))
                         (self (body te))))
               ((applp te)
                (multiple-value-bind (op args) (spine te)
                  (funcall rec-appl te (self op)
                           (mapcar #'self args)))))))
    #'self))

(defun tmap-atomos (base)
  "Return a function that maps the function BASE on the atoms of its
argument."
  (ttrav (lambda (te bound domain body)
           (cond
             ((prodp te)
              (make-prod bound domain body))
             ((abstp te)
              (make-abst bound domain body))))
         (lambda (te op args)
           (declare (ignore te))
           (make-appl op (car args) (cdr args)))
         base))

(defmacro atmap-atom-aux (base)
  (let ((it (intern "IT")))
    `(tmap-atomos (lambda (,it)
                   (declare (ignorable ,it))
                   ,base))))

(defmacro atmap-atomos (base te)
  "Map the expression BASE where `it' is bound to the atom over atoms of TE."
  `(funcall (atmap-atom-aux ,base) ,te))

(defun pvars-in (te)
  "Gather all pattern variables of TE"
  (funcall (ttrav (lambda (te bound domain body)
                    (declare (ignore te bound))
                    (nunion domain body))
                  (lambda (te op args)
                    (declare (ignore te))
                    (reduce (lambda (acc a) (nunion a acc))
                            args :initial-value op))
                  (lambda (te)
                    (if (pvarp te)
                        (list te))))
           te))
