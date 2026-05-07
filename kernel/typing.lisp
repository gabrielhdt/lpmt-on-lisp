(in-package :kernel)
(export '(context context-p infer typecheck))

(declaim (optimize (speed 0) (space 0) (debug 3)))

(defun context-p (thing)
  (when (listp thing)
    (every #'term-p thing)))

(deftype context ()
  (and 'list '(satisfies context-p)))

(declaim (ftype (function (signature context term) term) infer))
(defun infer (sig ctx te)
  (cond
    ((box-p te) (error "[box] is not typable"))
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
                (error "Expected type of [~a]: [~a], got [~a]" tail
                       (prod-domain hd-dom) (infer sig ctx tail)))
            (error "Type of [~a] should be a product, got [~a]."
                   head hd-dom)))))
    ((prod-p te)
     (with-slots (domain range) te
       (let ((dom-ty (infer sig ctx domain))
             (ran-ty (infer sig (cons domain ctx) range)))
         (cond
           ((and (star-p dom-ty) (star-p ran-ty)) :star)
           ((and (star-p dom-ty) (box-p ran-ty)) :box)
           (t (error "Illegal product [~a], only (*, *, *) or (box, box, box)
allowed." te))))))))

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
