(in-package :kernel)

(export '(signature signature-p find-sig add-sig))

(defstruct (decl (:constructor make-decl (type definition)) )
  (type 'box :type term)
  (definition nil :type (or null term)))

(defun signature-p (thing)
  (and (listp thing)
       (every #'(lambda (e) (and (consp e) (symbolp (car e))
                                 (decl-p (cdr e))))
              thing)))
(deftype signature () '(satisfies signature-p))

(declaim (ftype (function (signature symbol) (values term term)) find-sig))
(defun find-sig (sig sym)
  "Return the type and the definition of symbol SYM in signature SIG."
  (aif (assoc sym sig)
       (with-slots (definition type) (cdr it)
         (values type definition))))

(declaim
 (ftype (function (signature symbol term &optional term) signature) add-sig))
(defun add-sig (sig sym type &optional definition)
  (acons sym (make-decl type definition) sig))
