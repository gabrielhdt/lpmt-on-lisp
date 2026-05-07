(in-package :terms)

(export
 '(;; Types
   pattern pvar
   term atom$ sort$ vari name prod abst appl

   ;; Recognisers
   pvarp
   termp
   sortp boxp starp
   binderp prodp abstp
   applp
   atom$p varip namep

   ;; Sorts
   +star+ +box+

   ;; Constructors
   make-name make-vari make-prod make-abst make-appl make-pvar

   ;; Accessors
   index id module
   domain body
   head tail
   destructuring-appl

   ;; Functions
   eqs shift substit))

;;;
;;; Classes
;;;

(defclass pattern () ()
  (:documentation "The class of patterns."))

(defclass atom$ (pattern)
  ((id :type symbol :accessor id :initarg :id))
  (:documentation "Atomic terms."))

(defclass pvar (atom$)
  ()
  (:documentation "Pattern variable. ID may be `nil' if the term it filters can
be forgotten."))

(defclass term (pattern) ()
  (:documentation "The class of all terms. They are patterns without pattern
variables."))

(defclass sort$ (term atom$)
  ()
  (:documentation "Sorts of the calculus (in the sense of the PTS)."))

(defparameter +box+ (make-instance 'sort$ :id :box)
  "The type of kinds. Sometimes called Kind.")

(defparameter +star+ (make-instance 'sort$ :id :star)
  "The type of types. Sometimes called Type.")

(defclass vari (term atom$)
  ((index :type integer :accessor index :initarg :index :initform 0))
  (:documentation "Bound variables (represented as de Bruijn indexes"))

(defclass name (term atom$)
  ((module :type symbol :accessor module :initarg :module))
  (:documentation "A name (a constant or definition typically)."))

(defclass appl (term)
  ((head :type pattern :initarg :head :accessor head)
   (tail :type pattern :initarg :tail :accessor tail))
  (:documentation "Application of two terms."))

(defclass binder (term)
  ((domain :type pattern :initarg :domain :accessor domain)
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

(defun atom$p (thing)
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

(defun make-vari (index &optional id)
  (assert (<= 0 index))
  (make-instance 'vari :index index :id id))

(defun make-name (id &optional mod)
  (make-instance 'name :module mod :id id))

(declaim (ftype (function (pattern pattern &rest *) (values pattern &optional)) make-appl))
(defun make-appl (op arg &rest arguments)
  "Apply term OP to argument arguments ARG and ARGUMENTS. ARGUMENTS may be
lists, in which case they are concatenated."
  (labels ((mkappl (hd tl)
             (if (listp tl)
                 (reduce #'mkappl tl :initial-value hd)
                 (make-instance 'appl :head hd :tail tl))))
    (reduce #'mkappl arguments :initial-value (mkappl op arg))))

(defun make-prod (domain body)
  (make-instance 'prod :domain domain :body body))

(defun make-abst (domain body)
  (make-instance 'abst :domain domain :body body))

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

(defgeneric shift (d m &optional c)
  (:documentation "D-place shift of term M above cutoff C."))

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
  (make-prod (shift d (domain m) c)
             (shift d (body m) (1+ c))))

(defmethod shift (d (m abst) &optional (c 0))
  (make-abst (shift d (domain m) c)
             (shift d (body m) (1+ c))))

(defmethod shift (d (m appl) &optional (c 0))
  (make-appl (shift d (head m) c) (shift d (tail m) c)))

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
  (make-prod (substit* v s (domain m))
             (substit* (1+ v) (shift 1 s) (body m))))

(defmethod substit* (v s (m abst))
  (make-abst (substit* v s (domain m))
             (substit* (1+ v) (shift 1 s) (body m))))

(defmethod substit* (v s (m appl))
  (make-appl (substit* v s (head m))
             (substit* v s (tail m))))
