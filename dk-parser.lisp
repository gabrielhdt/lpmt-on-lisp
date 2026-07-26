(in-package :lpmt-on-lisp.dk)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun optional-symbol-p (sym)
    (and
     (symbolp sym)
     (plusp (length (symbol-name sym)))
     (char= (char (symbol-name sym) 0) #\?)))

  (defun strip-optional-marker (sym)
    (intern (subseq (symbol-name sym) 1) (symbol-package sym)))

  (defun generate-rhs (action symbols opt-idxs mask)
    "Generate the RHS associated to the combination of optional
    indexes MASK."
    ;; For each symbol S at index I of SYMBOLS,
    ;; if it's not an optional variable (i.e. its position in SYMBOLS
    ;; isn't in OPT-IDXS)
    ;; or it's an optional variable but it is preserved by MASK,
    ;; then it is NOT replaced by NIL
    ;; This procedures builds the vector SYMS-AND-NILS from which we
    ;; extract two pieces of data:
    ;; - the LHS which is made of SYMS-WITH-NILS without NILS
    ;; - the associated parameters of the action for that rule,
    ;;   namely one variable per symbol in the latter vector
    ;; - the parameters to call ACTION with
    (let* ((syms-and-nils
             (loop for s in symbols
                   for i from 0
                   collect (let ((pos (position i opt-idxs)))
                             (and (or (null pos) (logbitp pos mask))
                                  (if (optional-symbol-p s)
                                      (strip-optional-marker s)
                                      s)))))
           (params (mapcar (lambda (s) (and s (gensym "V"))) syms-and-nils)))
      (append (remove nil syms-and-nils)
              (list `(lambda ,(remove nil params)
                       (funcall ,@action ,@params))))))

  (defun expand-rhs (rhs)
    "Right-hand sides come in three flavors. They may
1. just be a symbol,
2. be several symbols and
3. they may be symbols with an action. The expansion only works for
the latter case."
    (if (symbolp rhs)
        (list rhs)
        (let* ((action (last rhs))
               (symbols (butlast rhs))
               (opt-idxs (loop for s in symbols
                               for i from 0
                               when (optional-symbol-p s)
                                 collect i)))
          (if (null opt-idxs)
              ;; If there's no optional index, just transmit the RHS
              (list rhs)
              ;; We'll generate 2^(length symbols) rules, because we must
              ;; enumerate all the combinations of optional symbols. To
              ;; enumerate, we simply enumerate integers and consider
              ;; integers as bit vectors.
              (loop for mask from 0 below (ash 1 (length opt-idxs))
                    collect (generate-rhs action symbols opt-idxs mask)))))))

(defmacro define-parser* (name &body clauses)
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

(defun subst-vars (vars pat)
  "For each variable X in VARS, replace X by ?X into PAT."
  ;; Variables may be a cons of an id and a type
  (if (null vars) pat
      (subst-vars (cdr vars) (subst (symb #\? (car vars)) (car vars) pat))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun k-2 (a b &rest args)
    "Returns the second arguments."
    (declare (ignore a args))
    b)
  (defun term-parse-product (p1 id c dom p2 ar ran)
    (declare (ignore p1 c p2 ar))
    `(:-> ((,id ,dom)) ,ran))
  (defun gen-product (id c dom ar ran)
    (declare (ignore c ar))
    `(:-> ((,id ,dom)) ,ran))
  (defun term-parse-arrow (dom ar ran)
    (declare (ignore ar))
    `(:-> ((:_ ,dom)) ,ran))
  (defun term-parse-abst (p1 id c dom p2 ar body)
    (declare (ignore p1 c p2 ar))
    `(:=> ((,id ,dom)) ,body))
  (defun term-parse-abst* (id ar body)
    (declare (ignore ar))
    `(:=> ((,id _)) ,body))
  (defun gen-rule (b1 ctx b2 lhs ar rhs)
    (declare (ignore b1 b2 ar))
    (list (subst-vars ctx lhs) (subst-vars ctx rhs)))
  (defun gen-rule-empty (b1 b2 lhs ar rhs)
    (gen-rule b1 '() b2 lhs ar rhs)))

(define-parser* *entries-parser*
  (:start-symbol entries)
  (:terminals
   (nil
    star
    |_|
    qid
    id
    unknown-command
    def
    thm
    injective
    |:=| |.| |,| |;| |:| |(| |)| |{| |}| |[| |]| -> => --> ==))

  (decl
   (id |:| term (lambda (id c te)
                  (declare (ignore c))
                  (cons id te)))
   id)

  (rw-context
   (decl #'list)
   (decl |,| rw-context (lambda (d c ctx)
                          (declare (ignore c))
                          (cons d ctx))))

  (rule
   (|[| rw-context |]| term |-->| term #'gen-rule)
   (|[| |]| term |-->| term #'gen-rule-empty))

  (rules
   (rule |.| (lambda (r dot)
               (declare (ignore dot))
               (list r)))
   (rule rules #'cons))

  (entry
   (?def id |:| term |.| (lambda (def id c ty dot)
                           (declare (ignore def c dot))
                           `(lpmt-on-lisp:defaxiom! ,id ,ty)))
   (def id |:=| term |.| (lambda (d id ce te dot)
                           (declare (ignore d ce dot))
                           `(lpmt-on-lisp:defsym! ,id ,te)))
   (def id |:| term |:=| term |.| (lambda (d id co ty ce te dot)
                                    (declare (ignore d co ce dot))
                                    `(lpmt-on-lisp:defsym! ,id ,te ,ty)))
   (thm id |:=| term |.| (lambda (thm id ce te dot)
                           (declare (ignore thm ce dot))
                           `(lpmt-on-lisp:defsym! ,id ,te)))
   (thm id |:| term |:=| term |.| (lambda (thm id co ty ce te dot)
                                    (declare (ignore thm co ce dot))
                                    `(lpmt-on-lisp:defsym! ,id ,te ,ty)))
   (rules (lambda (rs) `(lpmt-on-lisp:defrules! () ,@rs)))

   (unknown-command (lambda (uc)
                      (declare (ignore uc))
                      `t)))

  (entries
   (entry #'list)
   (entry entries #'cons))

  (term
   (|(| id |:| sterm |)| -> term #'term-parse-product)
   (id |:| sterm -> term #'gen-product)
   (sterm -> term #'term-parse-arrow)
   (id |:| sterm => term #'term-parse-abst)
   (id => term #'term-parse-abst*)
   sterm)

  (sterm
   aterm
   (sterm aterm))

  (aterm
   id
   |_|
   (qid (lambda (qid)
          (declare (ignore qid))
          (error "Qualified identifiers not handled.")))
   (|(| term |)| #'k-2)
   (star (lambda (star)
           (declare (ignore star))
           :star))))

;; Entry point

(defun whitespaces-only-p (str)
  (zerop (length (string-trim '(#\Space #\Tab #\Newline #\Return #\Page) str))))

(defun translate (inp)
  "Translate a sequence of Dedukti commands into a sequence of
LPMT-on-Lisp commands."
  (typecase inp
    (stream
     (yacc:parse-with-lexer (lex (make-lexer inp)) *entries-parser*))
    (string
     (with-input-from-string (s inp)
       (with-lexer (l s)
         (yacc:parse-with-lexer (lex l) *entries-parser*))))
    (pathname
     (with-open-file (s inp)
       (with-lexer (l s)
         (yacc:parse-with-lexer (lex l) *entries-parser*))))))

(defun parse (inp)
  "Parse and scope and compile a sequence of Dedukti commands."
  (mapc #'eval (translate inp)))
