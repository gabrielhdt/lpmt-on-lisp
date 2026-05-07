(defpackage :dk-compiler
  (:documentation "Provide a compiler that transform Dedukti files to Lisp
forms.")
  (:nicknames :dkc)
  (:use :cl :esrap :utilities)
  (:export :process))

(in-package :dk-compiler)

(defrule whitespace (+ (or #\Space #\Tab #\Newline))
  (:constant nil))

(defrule dot (and (? whitespace) #\.)
  (:function second))

(defrule alphanumeric (alphanumericp character))

(defrule colon (and (? whitespace) #\: (? whitespace))
  (:function cadr))

(defrule comma (and (? whitespace) #\, (? whitespace))
  (:function second))

(defrule par-op (and #\( (? whitespace))
  (:function first))

(defrule par-cl (and (? whitespace) #\))
  (:function second))

(defrule -> (and (? whitespace) "->" (? whitespace))
  (:function second))

(defrule => (and (? whitespace) "=>" (? whitespace))
  (:function second))

(defrule --> (and (? whitespace) "-->" (? whitespace))
  (:function second))

(defrule def (and "def" (? whitespace))
  (:function first))

;;; Identifiers

(defrule id-char (or alphanumeric #\_ #\! #\?))

(defrule ident (and id-char (* (or id-char #\')))
  (:text t)
  (:function symb))

(defrule mident (and ident #\. ident)
  (:destructure (mod dot id)
    (declare (ignore mod dot id))
    (error "Not yet implemented")))

;;; Terms

;; Atomic term
(defrule aterm (or star ident wrapped-term)
  (:identity t))

(defrule wrapped-term (and par-op term par-cl)
  (:function second))

(defrule star "Type"
  (:constant :*))

;; S-exp terms
(defrule sterm (and aterm (* (and whitespace aterm)))
  (:destructure (hd tl)
    (if (null tl) hd (cons hd (mapcar #'cadr tl)))))

(defrule product (and (? par-op) (? (and ident colon)) sterm (? par-cl) -> term)
  (:destructure (p1 bd dom p2 ar ran)
    (declare (ignore p1 p2 ar))
    (let ((bd (if bd (car bd) (gensym))))
      `(:-> ,bd ,dom ,ran))))

(defrule abstraction (and ident (? (and colon sterm)) => term)
  (:destructure (id dom ar body)
    (declare (ignore ar))
    (let ((dom (if dom (cadr dom))))
      `(:=> ,id ,dom ,body))))

(defrule term (or abstraction product wrapped-term sterm))

(defrule pattern term)

(defrule context (? (and ident (* (and comma ident))))
  (:lambda (elt)
    (if elt (cons (car elt) (mapcar #'cadr (cadr elt))))))

(defun subst-vars (vars pat)
  "For each variable X in VARS, replace X by ?X into PAT."
  (if (null vars) pat
      (subst-vars (cdr vars) (subst (symb #\? (car vars)) (car vars) pat))))

(defrule rewrite-rule
    (and #\[ (? whitespace) context #\] (? whitespace) pattern --> term)
  (:destructure (sq1 w1 ctx sq2 w2 lhs lra rhs)
    (declare (ignore sq1 w1 sq2 w2 lra))
    (let ((lhs (subst-vars ctx lhs))
          (rhs (subst-vars ctx rhs)))
      `(commands:defrule! ,lhs ,rhs))))

(defrule axiom (and (? def) ident colon term)
  (:destructure (def id c ty)
    (declare (ignore def c dot))
    `(commands:defaxiom! ,id ,ty)))

(defrule entry (and (? whitespace) (or rewrite-rule axiom) dot)
  (:function second))

;; Entry point

(declaim (ftype (function (&optional stream) list) process))
(defun process (&optional (in *standard-input*))
  (let ((text nil))
    (do ((line (read-line in) (read-line in nil nil)))
        ((null line))
      (push line text))
    ;; Concatenate stdin joining with newlines
    (setf text (format nil "~{~a~%~^~}" (nreverse text)))
    (multiple-value-bind (out pos succ)
        (parse '(and (* entry) (? whitespace)) text)
      (declare (ignore pos))
      (if succ (car out) (error "Parse error")))))
