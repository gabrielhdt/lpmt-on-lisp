(in-package :terms)

(defclass term () ()
  (:documentation "The superclass of all terms."))

(defclass atom$ (term)
  ((id :type symbol :accessor id :initarg :id))
  (:documentation "Atomic terms."))

(defclass sort$ (atom$)
  ()
  (:documentation "Sorts of the calculus (in the sense of the PTS)."))

(defparameter +box+ (make-instance 'sort$ :id :box)
  "The type of kinds. Sometimes called Kind.")

(defparameter +star+ (make-instance 'sort$ :id :star)
  "The type of types. Sometimes called Type.")

(defclass vari (atom$)
  ((index :type integer :accessor index :initarg :index :initform 0))
  (:documentation "Bound variables (represented as de Bruijn indexes"))

(defclass name (atom$)
  ((module :type symbol :initarg :module))
  (:documentation "A name (a constant or definition typically)."))

(defclass appl (term)
  ((head :type term :initarg :head :accessor head)
   (tail :type term :initarg :tail :accessor tail))
  (:documentation "Application of two terms."))

(defclass binder (term)
  ((domain :type term :initarg :domain :accessor domain)
   (body :type term :initarg :body :accessor body)))

(defclass prod (binder) ()
  (:documentation "Dependent (or not) product, also noted (Πx: D, R) or
((x: D) → R)."))

(defclass abst (binder) ()
  (:documentation "Abstraction (λx: D, B)"))

(defun termp (thing)
  (typep thing 'term))

(defun atomp (thing)
  (typep thing 'atom$))

(defun boxp (thing)
  (eql thing +box+))

(defun starp (thing)
  (eql thing +star+))

(defun sortp (thing)
  (typep thing 'sort$))

(defun varip (thing)
  (typep thing 'vari))

(defun namep (thing)
  (typep thing 'name))

(defun applp (thing)
  (typep thing 'appl))

(defun prodp (thing)
  (typep thing 'prod))

(defun abstp (thing)
  (typep thing 'abst))

(defun make-vari (index &optional id)
  (assert (<= 0 index))
  (make-instance 'vari :index index :id id))

(defun make-name (mod id)
  (make-instance 'name :module mod :id id))

(declaim (ftype (function (term (or list term)) term) make-appl))
(defun make-appl (m args)
  (flet ((mkappl (hd tl)
           (make-instance 'appl :head hd :tail tl)))
    (if (listp args)
        (reduce #'mkappl args :initial-value m)
        (mkappl m args))))

(defun make-prod (domain body)
  (make-instance 'prod :domain domain :body body))

(defun make-abst (domain body)
  (make-instance 'abst :domain domain :body body))

(defgeneric shift (d m &optional c)
  (:documentation "D-place shift of term M above cutoff C."))

(defmethod shift (d (m sort$) &optional c)
  (declare (ignore d c))
  m)

(defmethod shift (d (m symbol) &optional c)
  (declare (ignore d c))
  m)

(defmethod shift ((d vari) (m vari) &optional (c 0))
  (if (< (vari-index m) c)
      (vari-index m)
      (+ (vari-index m) (vari-index d))))

(defmethod shift (d (m prod) &optional (c 0))
  (make-prod (shift d (domain m) c)
             (shift d (body m) (1+ c))))

(defmethod shift (d (m abst) &optional (c 0))
  (make-abst (shift d (domain m) c)
             (shift d (body m) (1+ c))))

(defmethod shift (d (m appl) &optional (c 0))
  (make-appl (shift d (head m) c) (shift d (tail m) c)))

(defgeneric substit (v s m)
  (:documentation "Substitution of variable V by term S in term M, sometimes
noted m[s/v]."))

(defmethod substit (v s (m sort$))
  (declare (ignore v s))
  m)

(defmethod substit (v s (m name))
  (declare (ignore v s))
  m)

(defmethod substit ((v vari) s (m vari))
  (if (= (index v) (index m)) s m))

(defmethod substit (v s (m prod))
  (make-prod (substit v s (domain m))
             (substit (1+ v) (shift 1 s) (body m))))

(defmethod substit (v s (m abst))
  (make-abst (substit v s (domain m))
             (substit (1+ v) (shift 1 s) (body m))))

(defmethod substit (v s (m appl))
  (make-appl (substit v s (head m))
             (substit v s (tail m))))

(declaim (ftype (function (term &optional list) (values term list)) appl-args))
(defun appl-args (m &optional args)
  "Break an application to return the operator and the arguments as a list.  For
instance, (appl-args (f a b c)) returns (values f '(a b c))"
  (if (applp m)
      (appl-args (head m) (cons (tail m) args))
      (values m args)))

(defmacro destructuring-appl ((op args) te &body body)
  `(multiple-value-bind (,op ,args) (appl-args ,te)
     ,@body))
