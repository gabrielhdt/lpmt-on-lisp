(in-package :lpmt-on-lisp.terms)

;;;
;;; Classes
;;;

(defclass pattern () ()
  (:documentation "The class of patterns."))

(defclass atomos (pattern)
  ()
  (:documentation "Atomic terms."))

(defclass pvar (atomos)
  ((id :type symbol :accessor id :initarg :id))
  (:documentation "Pattern variable. ID may be `nil' if the term it filters can
be forgotten."))

(defclass term (pattern) ()
  (:documentation "The class of all terms. They are patterns without pattern
variables."))

(defclass sort$ (term atomos)
  ((id :type symbol :accessor id :initarg :id))
  (:documentation "Sorts of the calculus (in the sense of the PTS)."))

(defparameter +box+ (make-instance 'sort$ :id :box)
  "The type of kinds. Sometimes called Kind.")

(defparameter +star+ (make-instance 'sort$ :id :star)
  "The type of types. Sometimes called Type.")

(defclass vari (term atomos)
  ((index :type integer :accessor index :initarg :index :initform 0))
  (:documentation "Bound variables (represented as de Bruijn indexes"))

(defclass name (term atomos)
  ((module :type symbol :accessor module :initarg :module)
   (id :type symbol :accessor id :initarg :id))
  (:documentation "A name (a constant or definition typically)."))

(defclass appl (term)
  ((head :type pattern :initarg :head :accessor head)
   (tail :type pattern :initarg :tail :accessor tail))
  (:documentation "Application of two terms."))

(defclass binder (term)
  ((bound :type string :initarg :bound :accessor bound
          :documentation "Name of the bound variable")
   (domain :type pattern :initarg :domain :accessor domain)
   (body :type pattern :initarg :body :accessor body)))

(defclass prod (binder) ()
  (:documentation "Dependent (or not) product, also noted (Πx: D, R) or
((x: D) → R)."))

(defclass abst (binder) ()
  (:documentation "Abstraction (λx: D, B)"))

;;;
;;; Recognisers
;;;

(defun pvarp (thing)
  (typep thing 'pvar))

(defun termp (thing)
  (typep thing 'term))

(defun atomosp (thing)
  (typep thing 'atomos))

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

(defun binderp (thing)
  (typep thing 'binder))

(defun applp (thing)
  (typep thing 'appl))

(defun prodp (thing)
  (typep thing 'prod))

(defun abstp (thing)
  (typep thing 'abst))

;;;
;;; Constructors
;;;

(defun make-pvar (&optional id)
  (make-instance 'pvar :id id))

(defun make-vari (index)
  (assert (<= 0 index))
  (make-instance 'vari :index index))

(defun make-name (id &optional mod)
  (make-instance 'name :module mod :id id))

(declaim (ftype (function (pattern pattern &rest t) (values pattern &optional)) make-appl))
(defun make-appl (op arg &rest arguments)
  "Apply term OP to argument arguments ARG and ARGUMENTS. ARGUMENTS may be
lists, in which case they are concatenated."
  (labels ((mkappl (hd tl)
             (if (listp tl)
                 (reduce #'mkappl tl :initial-value hd)
                 (make-instance 'appl :head hd :tail tl))))
    (reduce #'mkappl arguments :initial-value (mkappl op arg))))

(defun make-prod (name domain body)
  (make-instance 'prod :domain domain :body body :bound name))

(defun make-abst (name domain body)
  (make-instance 'abst :domain domain :body body :bound name))

(defun appl-args (m &optional args)
  "Break an application to return the operator and the arguments as a list.  For
instance, (appl-args (f a b c)) returns (values f '(a b c))"
  (if (applp m)
      (appl-args (head m) (cons (tail m) args))
      (values m args)))

(defmacro destructuring-appl ((op args) te &body body)
  "Bind OP to the operator of application TE and ARGS to the arguments in BODY.
If TE is not an application, OP is TE and ARGS is `nil'."
  `(multiple-value-bind (,op ,args) (appl-args ,te)
     ,@body))

;;;
;;; Syntactic equality
;;;

(defgeneric eqs (x y)
  (:documentation "Syntactic equality on terms"))

(defmethod eqs :around (x y)
  (or (eq x y) (call-next-method)))

(defmethod eqs ((x (eql +box+)) (y (eql +box+)))
  t)

(defmethod eqs ((x (eql +star+)) (y (eql +star+)))
  t)

(defmethod eqs ((x vari) (y vari))
  (= (index x) (index y)))

(defmethod eqs ((x name) (y name))
  (and (eql (id x) (id y))
       (eql (module x) (module y))))

(defmethod eqs ((x pvar) (y pvar))
  (eql (id x) (id y)))

(defmethod eqs ((x abst) (y abst))
  (and (eqs (domain x) (domain y))
       (eqs (body x) (body y))))

(defmethod eqs ((x prod) (y prod))
  (and (eqs (domain x) (domain y))
       (eqs (body x) (body y))))

(defmethod eqs ((x appl) (y appl))
  (and (eqs (head x) (head y))
       (eqs (tail x) (tail y))))

(defmethod eqs (x y)
  (declare (ignore x y))
  nil)

;;;
;;; Substitution related functions
;;;

(defgeneric shift (d te &optional cutoff)
  (:documentation "Increment by D the indices of free variables in
  term TE. Don't renumber free variables whose index is lower than C."))

(defmethod shift (d (m sort$) &optional c)
  (declare (ignore d c))
  m)

(defmethod shift (d (m name) &optional c)
  (declare (ignore d c))
  m)

(defmethod shift (d (m vari) &optional (c 0))
  (if (< (index m) c)
      m
      (make-vari (+ (index m) d))))

(defmethod shift (d (m prod) &optional (c 0))
  (make-prod (bound m)
             (shift d (domain m) c)
             (shift d (body m) (1+ c))))

(defmethod shift (d (m abst) &optional (c 0))
  (make-abst (bound m)
             (shift d (domain m) c)
             (shift d (body m) (1+ c))))

(defmethod shift (d (m appl) &optional (c 0))
  (make-appl (shift d (head m) c) (shift d (tail m) c)))

(defgeneric abstract (te &optional depth)
  (:documentation "Turn any symbol in TE into a bound variable that
  references a top-most lambda."))

(defmethod abstract ((te symbol) &optional (depth 0))
  ;; The free variable case to be abstracted
  (declare (ignore te))
  (make-vari depth))

(defmethod abstract ((te vari) &optional depth)
  ;; Another bound variable
  (declare (ignore depth))
  te)

(defmethod abstract ((te appl) &optional (depth 0))
  (make-appl (abstract (head te) depth)
             (abstract (tail te) depth)))

(defmethod abstract ((te abst) &optional (depth 0))
  (make-instance 'abst :domain (abstract (domain te) depth)
                       :bound (bound te)
                       :body (abstract te (1+ depth))))

(defmethod abstract ((te prod) &optional (depth 0))
  (make-instance 'prod :domain (abstract (domain te) depth)
                       :bound (bound te)
                       :body (abstract (body te) (1+ depth))))

(defun make-abst* (domain f)
  "Higher order abstract syntax style abstraction creation. Produce
the abstraction of the form λx:DOMAIN.(funcall F x)."
  (let ((bound (gensym "X")))
    (make-instance 'abst :domain domain
                         :bound (string bound)
                         :body (abstract (funcall f bound)))))

(defun make-prod* (domain f)
  "Higher order abstract syntax style product creation. Create a
product of the form Πx:DOMAIN.(funcall F x)."
  (let ((bound (gensym "X")))
    (make-instance 'prod :domain domain
                         :bound (string bound)
                         :body (abstract (funcall f bound)))))

(declaim (ftype (function (vari term term) (values term &optional)) substit))
(defun substit (v s m)
"Substitution of variable V by term S in term M, sometimes noted m[s/v]."
  (substit* (index v) s m))

(defgeneric substit* (v s m)
  (:documentation "Substitution of variable V by term S in term M, sometimes
noted m[s/v]."))

(defmethod substit* (v s (m sort$))
  (declare (ignore v s))
  m)

(defmethod substit* (v s (m name))
  (declare (ignore v s))
  m)

(defmethod substit* (v s (m vari))
  (if (= v (index m)) s m))

(defmethod substit* (v s (m prod))
  (make-prod (bound m)
             (substit* v s (domain m))
             (substit* (1+ v) (shift 1 s) (body m))))

(defmethod substit* (v s (m abst))
  (make-abst (bound m)
             (substit* v s (domain m))
             (substit* (1+ v) (shift 1 s) (body m))))

(defmethod substit* (v s (m appl))
  (make-appl (substit* v s (head m))
             (substit* v s (tail m))))
