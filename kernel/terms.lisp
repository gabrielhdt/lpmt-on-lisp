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

(defmethod print-object ((v pvar) stream)
  (print-unreadable-object (v stream)
    (princ #\? stream)
    (princ (id v) stream)))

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

(defclass funid (term atomos)
  ((module :type symbol :reader module :initarg :module)
   (id :type symbol :reader id :initarg :id)
   (stamp :type symbol :initform (gensym "FUNID-STAMP-")))
  ;; When we serialise signatures, we may have to use integers instead
  ;; of symbols for stamps
  (:documentation "The identifier of a function."))

(declaim (ftype (function (funid funid) t) funid=))
(defun funid= (f g)
  (eq (slot-value f 'stamp) (slot-value g 'stamp)))

(defmethod print-object ((f funid) s)
  (print-unreadable-object (f s)
    (with-slots ((m module) (i id)) f
      (format s "~a.~a" m i))))

(defclass appl (term)
  ((head :type pattern :initarg :head :accessor head)
   (tail :type pattern :initarg :tail :accessor tail))
  (:documentation "Application of two terms."))

(defmethod print-object ((te appl) stream)
  (print-unreadable-object (te stream)
    (with-slots (head tail) te
      (format stream "~a ~a" head tail))))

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

(defun funidp (thing)
  (typep thing 'funid))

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

(defun make-funid (mod id)
  (make-instance 'funid :id id :module mod))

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

(defmethod eqs ((x funid) (y funid))
  (funid= x y))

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

(defmethod shift (d (m funid) &optional c)
  (declare (ignore d c))
  m)

(defmethod shift (d (m vari) &optional (c 0))
  (if (< (index m) c)
      m
      (make-vari (+ (index m) d))))

(defmethod shift (d (m prod) &optional (c 0))
  (make-prod (bound m)
             (and (domain m) (shift d (domain m) c))
             (shift d (body m) (1+ c))))

(defmethod shift (d (m abst) &optional (c 0))
  (make-abst (bound m)
             (and (domain m) (shift d (domain m) c))
             (shift d (body m) (1+ c))))

(defmethod shift (d (m appl) &optional (c 0))
  (make-appl (shift d (head m) c) (shift d (tail m) c)))

(defclass hole (pattern)
  ((stamp :type symbol :initarg :stamp :reader stamp))
  (:documentation "A hole to be abstracted. It should only appear to
  create binders conveniently, in terms below a call to `abstract'. It
  may be generalised to represent all free variables."))

(defun make-hole ()
  (make-instance 'hole :stamp (gensym "HOLE")))

(defgeneric abstract (hole te &optional depth)
  (:documentation "Turn any symbol in TE into a bound variable that
  references a top-most lambda."))

(defmethod abstract ((me hole) (te hole) &optional (depth 0))
  ;; The hole to be abstracted
  (if (eq (stamp me) (stamp te))
      (make-vari depth)
      te))

(defmethod abstract ((me hole) (te atomos) &optional depth)
  (declare (ignore me depth))
  te)

(defmethod abstract ((me hole) (te appl) &optional (depth 0))
  (make-appl (abstract me (head te) depth)
             (abstract me (tail te) depth)))

(defmethod abstract ((me hole) (te abst) &optional (depth 0))
  (make-instance 'abst :domain (and (domain te) (abstract me (domain te) depth))
                       :bound (bound te)
                       :body (abstract me (body te) (1+ depth))))

(defmethod abstract ((me hole) (te prod) &optional (depth 0))
  (make-instance 'prod :domain (and (domain te) (abstract me (domain te) depth))
                       :bound (bound te)
                       :body (abstract me (body te) (1+ depth))))

(defun make-abst* (domain f)
  "Higher order abstract syntax style abstraction creation. Produce
the abstraction of the form λx:DOMAIN.(funcall F x)."
  (let ((hole (make-hole)))
    (make-instance 'abst :domain domain
                         :bound (string (stamp hole))
                         :body (abstract hole (funcall f hole)))))

(defun make-prod* (domain f)
  "Higher order abstract syntax style product creation. Create a
product of the form Πx:DOMAIN.(funcall F x)."
  (let ((hole (make-hole)))
    (make-instance 'prod :domain domain
                         :bound (string (stamp hole))
                         :body (abstract hole (funcall f hole)))))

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

(defmethod substit* (v s (m funid))
  (declare (ignore v s))
  m)

(defmethod substit* (v s (m vari))
  (if (= v (index m)) s m))

(defmethod substit* (v s (m prod))
  (make-prod (bound m)
             (and (domain m) (substit* v s (domain m)))
             (substit* (1+ v) (shift 1 s) (body m))))

(defmethod substit* (v s (m abst))
  (make-abst (bound m)
             (and (domain m) (substit* v s (domain m)))
             (substit* (1+ v) (shift 1 s) (body m))))

(defmethod substit* (v s (m appl))
  (make-appl (substit* v s (head m))
             (substit* v s (tail m))))
