(in-package :lpmt-on-lisp.dk)

(defun subst-vars (vars pat)
  "For each variable X in VARS, replace X by ?X into PAT."
  ;; Variables may be a cons of an id and a type
  (if (null vars) pat
      (subst-vars (cdr vars) (subst (symb #\? (car vars)) (car vars) pat))))

;; (cl-lex:define-string-lexer lexer
;;   ;; FIXME: doesn't handle nested comments
;;   "\\(;([^;]|;[^\\)])*;\\)"             ;ignore comments
;;   ("==" (return (values '|==| $@)))
;;   ("-->" (return (values '--> $@)))
;;   ("->" (return (values '-> $@)))
;;   ("=>" (return (values '=> $@)))
;;   (":=" (return (values '|:=| $@)))
;;   ("\\[" (return (values '|[| $@)))
;;   ("\\]" (return (values '|]| $@)))
;;   ("\\(" (return (values '|(| $@)))
;;   ("\\)" (return (values '|)| $@)))
;;   ("\\." (return (values '|.| $@)))
;;   ("," (return (values '|,| $@)))
;;   (":" (return (values '|:| $@)))
;;   ("_" (return (values '|_| '_)))
;;   ("#[a-zA-Z]+.*\\." (return (values '|unknown-command| $@)))
;;   ("Type" (return (values 'star :*)))
;;   ("def" (return (values '|def| $@)))
;;   ("thm" (return (values '|def| $@)))   ;no difference between thm and def yet
;;   ("injective" (return (values '|def| $@))) ;injectivity not taken into account yet
;;   ("injective" (return (values '|injective| $@)))
;;   ("\\{\\|.*\\|\\}" (return (values 'id (symb $@))))
;;   ("\\{" (return (values '|{| $@)))
;;   ("\\}" (return (values '|}| $@)))
;;   ("[a-zA-Z0-9_]+\\.[a-zA-Z0-9_!?][a-zA-Z0-9_'!?]*" (return (values 'qid $@)))
;;   ("[a-zA-Z0-9_!?][a-zA-Z0-9_'!?]*" (return (values 'id (symb $@)))))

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

;; Parse terms

;;; WARNING the term parser is duplicated between the term parser
;;; itself and the entries parser

(yacc:define-parser *term-parser*
  (:start-symbol term)
  (:terminals (star qid id |(| |)| |:| -> =>))

  (term
   (|(| id |:| sterm |)| -> term #'term-parse-product)
   (id |:| sterm -> term #'gen-product)
   (sterm -> term #'term-parse-arrow)
   (|(| id |:| sterm |)| => term #'term-parse-abst)
   sterm)
  
  (sterm
   aterm
   (sterm aterm))

  (aterm
   id
   (qid (lambda (qid)
          (declare (ignore qid))
          (error "Qualified identifiers not handled.")))
   (|(| term |)| #'k-2)
   (star (lambda (star)
           (declare (ignore star))
           (break)
           :star))))

(defun term-parse (inp)
  (cond
    ((stringp inp)
     (with-input-from-string (src inp)
       (yacc:parse-with-lexer (lex (make-lexer src)) *term-parser*)))
    ((streamp inp)
     (yacc:parse-with-lexer
      (lex (make-lexer (alexandria:read-stream-content-into-string inp)))
      *term-parser*))))

(yacc:define-parser *entries-parser*
  (:start-symbol entries)
  (:terminals
   (nil
    star
    |_|
    qid
    id
    unknown-command
    def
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
   (def id |:| term |.| (lambda (def id c ty dot)
                          (declare (ignore def c dot))
                          `(lpmt-on-lisp:defaxiom! ,id ,ty)))
   (id |:| term |.| (lambda (id c ty dot)
                      (declare (ignore c dot))
                      `(lpmt-on-lisp:defaxiom! ,id ,ty)))
   (def id |:=| term |.| (lambda (d id ce te dot)
                             (declare (ignore d ce dot))
                             `(lpmt-on-lisp:defsym! ,id ,te)))
   (def id |:| term |:=| term |.| (lambda (d id co ty ce te dot)
                                      (declare (ignore d co ce dot))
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
  (flet ((parse (s)
           (check-type s stream)
           (let ((l (make-lexer s)))
             (yacc:parse-with-lexer (lex l) *entries-parser*))))
    (typecase inp
      (stream
       (parse inp))
      (string
       (with-input-from-string (s inp)
         (parse s)))
      (pathname
       (with-open-file (s inp)
         (parse s))))))

(defun parse (inp)
  "Parse and scope and compile a sequence of Dedukti commands."
  (mapc #'eval (translate inp)))
