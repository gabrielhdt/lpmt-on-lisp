(in-package :lpmt-on-lisp.dk)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun optional-symbol-p (sym)
    (and
     (symbolp sym)
     (plusp (length (symbol-name sym)))
     (char= (char (symbol-name sym) 0) #\?)))

  (defun strip-optional-marker (sym)
    (intern (subseq (symbol-name sym) 1) (symbol-package sym)))

  (defun choices (x)
    "If X is a valid grammar choice, return it else return nil. A
valid choice is either a symbol of the form ?F or a list of two or
more symbols."
    (cond
      ((optional-symbol-p x)
       (list nil (strip-optional-marker x)))
      ((and (listp x) (<= 2 (length x)))
       x)
      (t nil)))

  (defun cartesian-product (choices)
    "Cartesian product of a list of choices."
    (if (null choices)
        (list nil)
        (loop for x in (car choices)
              append (loop for y in (cartesian-product (cdr choices))
                           collect (cons x y)))))

  (defun generate-rhs (action symbols choice-idxs attribution)
    "Generate the RHS associated to the combination of choices
ATTRIBUTION."
    ;; For each symbol S at index I of SYMBOLS,
    ;; if it's a choice variable, i.e. its index I is in CHOICE-IDXS
    ;; at index II
    ;; then it is replaced by its ATTRIBUTION at index II
    ;; This procedure buils the list instance that contains a suitable
    ;; instance of symbols for the rhs.
    (let* ((instance
             (loop for s in symbols
                   for i from 0
                   collect (let ((pos (position i choice-idxs)))
                             (if (null pos)
                                 s
                                 (nth pos attribution)))))
           (params (mapcar (lambda (s) (and s (gensym "V"))) instance)))
      (append (remove nil instance)
              (list `(lambda ,(remove nil params)
                       (funcall ,@action ,@params))))))

  (defun expand-rhs (rhs)
    "Right-hand sides come in three flavors. They may be
1. a symbol,
2. a list symbols or
3. a list of symbols ended with a function.

The expansion is the function #'list on the two first cases and if
there's no symbol that starts with a question mark."
    (if (symbolp rhs)
        (list rhs)
        (let* ((action (last rhs))
               (symbols (butlast rhs))
               ;; i ∈ choice-idxs → (nth symbols i) is a choice
               (choice-idxs (loop for s in symbols
                                  for i from 0
                                  when (choices s)
                                    collect i))
               (choices-and-nils (mapcar #'choices symbols))
               (choices-only (remove-if #'null choices-and-nils)))
          (if (null choice-idxs)
              ;; If there's no optional index, just transmit the RHS
              (list rhs)
              (loop for attribution in (cartesian-product choices-only)
                    collect (generate-rhs action symbols choice-idxs attribution)))))))

;; Tests on identity cases
(assert (eq 'foo (car (expand-rhs 'foo))))
(assert (equalp '((foo bar)) (expand-rhs '(foo bar))))
(assert (equalp '((foo bar #'list)) (expand-rhs '(foo bar #'list))))

(defmacro define-parser* (name &body clauses)
  "Syntactic extension of YACC:DEFINE-PARSER.
In right-hand-sides of the form (symbol ... action), symbols prefixed
by a question mark, such as ?foo are considered as options and lists
of two or more elements are considered as choices

For instance, the grammar
((foo ...)
 (bar ...)
 (s (foo ?bar (foo bar) #'list)))

is equivalent to

((foo ...)
 (bar ...)
 (s (foo bar foo #'list)
    (foo bar bar #'list)
    (foo foo (lambda (x y) (list x nil y)))
    (foo bar (lambda (x y) (list x nil y)))))

and equivalent to the following ABNF

foo = ...
bar = ...
s = foo [bar] (foo / bar)"
  `(yacc:define-parser ,name
     ,@(mapcar (lambda (clause)
                 (if (keywordp (car clause))
                     ;; If the clause is an option, it's not changed
                     ;; (options are marked by a keyword)
                     clause
                     (list* (car clause)
                            (loop for rhs in (cdr clause)
                                  append (expand-rhs rhs)))))
               clauses)))
