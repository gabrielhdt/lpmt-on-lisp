(in-package :kernel)
(export '(context context-p infer typecheck
          top-sort rule-error rule-error-culprit
          application-mismatch application-mismatch-expected
          application-mismatch-got
          application-not-prod application-not-prod-operator))

(declaim (optimize (speed 0) (space 0) (debug 3)))

(defun context-p (thing)
  (when (listp thing)
    (every #'term-p thing)))

(deftype context ()
  (and 'list '(satisfies context-p)))

;; Conditions and error management

(define-condition typing-error (error)
  ((context :initarg :context :accessor typing-error-context))
  (:documentation "The top class for errors raised during typing."))
(define-condition top-sort (typing-error) ()
  (:documentation "Raised when trying to type the top-sort box."))
(define-condition rule-error (typing-error)
  ((culprit :initarg :culprit :accessor rule-error-culprit :type term))
  (:documentation "Raised when typing an ill-typed product. The rules of LPMT
are (*, *, *) and (*, box, box)."))
(define-condition application-mismatch (typing-error)
  ((expected :initarg :expected
             :accessor application-mismatch-expected
             :type term)
   (got :initarg :got
        :accessor application-mismatch-got
        :type term))
  (:documentation "Raised when typing an ill-typed application f x where f:
(-> x A B) and x: C with C not convertible with A."))
(define-condition application-not-prod (typing-error)
  ((operator :initarg :culprit :accessor application-not-prod-operator
             :type term))
  (:documentation "Raised when a symbol that does not have a product type is
applied to something."))

(declaim (ftype (function (signature context term) term) infer))
(defun infer (sig ctx te)
  "Infer the type of term TE in context CTX with symbols of signature SIG.
Either it returns the inferred type of TE or it raises a condition of type
`typing-error'."
  (cond
    ((box-p te) (error 'top-sort :context ctx))
    ((star-p te) :box)
    ((vari-p te) (nth te ctx))
    ((symbolp te) (multiple-value-bind (typ defn rules) (find-sig sig te)
                    (declare (ignore defn rules))
                    typ))
    ((abst-p te)
     (with-slots (domain body) te
       (make-prod domain (infer sig (cons domain ctx) body))))
    ((appl-p te)
     (with-slots (head tail) te
      (let ((hd-dom (infer sig ctx head)))
        (if (prod-p hd-dom)
            (if (typecheck sig ctx tail (prod-domain hd-dom))
                (shift -1 (substit 0 (shift 1 tail) (prod-range hd-dom)))
                (error 'application-mismatch :context ctx
                                             :expected (prod-domain hd-dom)
                                             :got (infer sig ctx tail)))
            (error 'application-not-prod :context ctx :operator head)))))
    ((prod-p te)
     (with-slots (domain range) te
       (let ((dom-ty (infer sig ctx domain))
             (ran-ty (infer sig (cons domain ctx) range)))
         (cond
           ((and (star-p dom-ty) (star-p ran-ty)) :star)
           ((and (star-p dom-ty) (box-p ran-ty)) :box)
           (t (error 'rule-error :context ctx :culprit te))))))))

(declaim (ftype (function (signature term term) boolean) convertible-p))
(defun convertible-p (sig te1 te2)
  (or (equalp te1 te2)                  ;syntactic check
      (let ((w1 (whnf sig te1)) (w2 (whnf sig te2)))
        (or (equalp w1 w2)
            (let ((s1 (snf sig w1)) (s2 (snf sig w2)))
              (equalp s1 s2))))))

(declaim (ftype (function (signature context term term) boolean) typecheck))
(defun typecheck (sig ctx te ty)
  (let ((te-ty (infer sig ctx te)))
    (convertible-p sig te-ty ty)))
