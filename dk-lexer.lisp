(in-package :lpmt-on-lisp.dk)

(defparameter *keywords*
  '(("Type" . star)
    ("def" . def)
    ("injective" . injective)
    ("thm" . thm))
  "Mapping from keywords to their token representation.")

(defparameter *hash-commands*
  '(("EVAL" . |#eval|)
    ("REQUIRE" . |#require|)
    ("CHECK" . |#check|)
    ("CHECKNOT" . |#checknot|)
    ("ASSERT" . |#assert|)
    ("ASSERTNOT" . |#assertnot|)
    ("PRINT" . |#print|)
    ("INFER" . |#infer|))
  "Hash commands and their associated symbol.")

(define-condition lexer-error (error)
  ((line :initarg :line :reader lexer-error-line)
   (column :initarg :column :reader lexer-error-column))
  (:report (lambda (c stream)
             (format stream "Lexer error at ~A:~A"
                     (lexer-error-line c)
                     (lexer-error-column c)))))

(define-condition unknown-hash-command (lexer-error)
  ((command :initarg :command :reader unknown-hash-command-command))
  (:report (lambda (c stream)
             (format stream "Unknown hash command #~A at ~A:~A"
                     (unknown-hash-command-command c)
                     (lexer-error-line c)
                     (lexer-error-column c)))))

(define-condition invalid-character (lexer-error)
  ((character :initarg :character :reader invalid-character-character))
  (:report (lambda (c stream)
             (format stream "Invalid character ~S at ~A:~A"
                     (invalid-character-character c)
                     (lexer-error-line c)
                     (lexer-error-column c)))))

(define-condition invalid-digit (lexer-error)
  ((character :initarg :character :reader invalid-digit-character))
  (:report (lambda (c stream)
             (format stream "Invalid character ~S at ~A:~A. Expected a digit."
                     (invalid-digit-character c)
                     (lexer-error-line c)
                     (lexer-error-column c)))))

(defun whitespacep (c)
  (check-type c character)
  (case c
    (#\Space t)
    (#\Newline t)
    (#\Tab t)
    (otherwise nil)))

(defun identifier-char-p (c)
  (and (characterp c)
       (or (alpha-char-p c)
           (digit-char-p c)
           (member c
                   '(#\_ #\? #\' #\+ #\* #\~ #\& #\^ #\@ #\= #\$ #\% #\/ #\< #\| #\- #\\ #\>)))))

(defstruct (lexer (:constructor make-lexer (src)))
  (src nil :read-only t)
  lookahead
  (strbuf (make-array 8 :fill-pointer 0 :adjustable t :element-type 'character)))

(defun next (lexer &optional (eof-error-p t))
  "If EOF-ERROR-P is NIL, the symbol 'EOF is returned upon end of file."
  (check-type lexer lexer)
  (let ((lah (lexer-lookahead lexer)))
    (if lah
        (progn
          (setf (lexer-lookahead lexer) nil)
          lah)
        (read-char (lexer-src lexer) eof-error-p 'eof))))

(defun reset-strbuf (lexer)
  (setf (fill-pointer (lexer-strbuf lexer)) 0))

(defun extract-and-clear-strbuf (lexer)
  (check-type lexer lexer)
  "Returns a copy of the buffer of the lexer and resets it."
  (prog1 (copy-array (lexer-strbuf lexer))
    (reset-strbuf lexer)))

(defun backtrack (lexer char)
  (assert (null (lexer-lookahead lexer))
          (lexer)
          "backtrack or peek called twice in a row on lexer ~a" lexer)
  (setf (lexer-lookahead lexer) char))

(defun peek (lexer)
  (check-type lexer lexer)
  (if (lexer-lookahead lexer)
      (lexer-lookahead lexer)
      (progn
        (let ((c (read-char (lexer-src lexer))))
          (setf (lexer-lookahead lexer) c)
          c))))

(defmacro with-lexer ((l src) &body body)
  `(let ((,l (make-lexer ,src)))
     ,@body))

(defun lex (lexer)
  (check-type lexer lexer)
  (named-lambda lex* ()
    (let ((c (next lexer nil)))
      (cond
        ((and (symbolp c) (eq c 'eof))
         (values nil nil))
        ((char= #\( c) 
         (case (peek lexer)
           (#\;
            (next lexer)                ;consume semicolon
            (lex-comment #'lex* lexer))
           (otherwise (values '|(| nil))))
        ((char= #\) c) (values '|)| nil))
        ((char= c #\[) (values '|[| nil))
        ((char= c #\]) (values '|]| nil))
        ((char= c #\{)
         (case (peek lexer)
           (#\|
            (next lexer)                ;consume bar
            (lex-moustache lexer))
           (otherwise (values '|{| nil))))
        ((char= c #\}) (values '|}| nil))
        ((char= c #\,) (values '|,| nil))
        ((char= c #\.) (values '|.| nil))
        ((char= c #\_) (values '|_| nil))
        ((char= c #\:)
         (case (peek lexer)
           (#\=
            (next lexer)                ;consume character
            (values '|:=| nil))
           (otherwise
            (values '|:| nil))))
        ((char= c #\#) (lex-command lexer))
        ((char= c #\-)
         (case (next lexer)
           (#\> (values '-> nil))
           (#\- (case (next lexer) 
                  (#\> (values '--> nil))
                  (otherwise (error "Lexer error: expected \">\" after \"--\""))))
           (otherwise (error "Lexer error: expected \"-\" or \">\" after \"-\""))))
        ((char= c #\=)
         (case (next lexer)
           (#\= (values '== nil))
           (#\> (values '=> nil))
           (otherwise (error "Lexer error: expected \"=\" or \">\" after \"=\""))))
        ((digit-char-p c)
         (vector-push-extend c (lexer-strbuf lexer))
         (lex-number lexer))
        ((whitespacep c)
         ;; Just ignore whitespace and restart lexer on next character
         (lex*))
        ((identifier-char-p c)
         (vector-push-extend c (lexer-strbuf lexer))
         (lex-identifier-or-keyword lexer))))))

(defun lex-identifier-or-keyword (lexer)
  (check-type lexer lexer)
  ;; This lexer may consume the end of file because it has no clear
  ;; right delimitation
  (let ((c (next lexer nil)))
    (if (identifier-char-p c)
        (progn
          (vector-push-extend c (lexer-strbuf lexer))
          (lex-identifier-or-keyword lexer))
        (progn
          (unless (eq c 'eof)
            (backtrack lexer c))
          (let ((str (prog1 (copy-array (lexer-strbuf lexer))
                       (reset-strbuf lexer))))
            (if-let ((it (assoc str *keywords* :test #'equal)))
              ;; Be sure to use #'equal to be case sensitive
              (values (cdr it) (intern (string-upcase (cdr it)) :keyword))
              (values 'id str)))))))

(defun lex-moustache (lexer)
  "Lex an identifier of the form {|foo bar|}"
  (check-type lexer lexer)
  (let ((c (next lexer)))
    (case c
      (#\| (case (peek lexer)
             (#\}
              (next lexer)              ;consume character
              (multiple-value-prog1 (values 'id (copy-array (lexer-strbuf lexer)))
                (reset-strbuf lexer)))
             (otherwise
              (next lexer)              ;consume character
              (vector-push-extend #\| (lexer-strbuf lexer))
              (lex-moustache lexer))))
      (otherwise
       (vector-push-extend c (lexer-strbuf lexer))
       (lex-moustache lexer)))))

(defun lex-comment (lex-cont lexer &optional (depth 0))
  (check-type lex-cont function)
  (check-type lexer lexer)
  (case (next lexer)
    (#\; (case (next lexer)
           (#\) (if (zerop depth)
                    (funcall lex-cont)
                    (lex-comment lex-cont lexer (1- depth))))))
    (#\( (case (next lexer)
           (#\; (lex-comment lex-cont lexer (1+ depth)))
           (otherwise (lex-comment lex-cont lexer depth))))
    (otherwise (lex-comment lex-cont lexer depth))))

(defun lex-command (lexer)
  (check-type lexer lexer)
  (let ((c (next lexer)))
    (if (alpha-char-p c)
        (progn
          (vector-push-extend c (lexer-strbuf lexer))
          (lex-command lexer))
        (let ((cmd (prog1 (copy-array (lexer-strbuf lexer))
                     (reset-strbuf lexer))))
          (backtrack lexer c)
          (if-let ((it (assoc cmd *hash-commands* :test #'equal)))
            (values (cdr it) cmd)
            (error 'unknown-hash-command
                   :command cmd
                   :line nil
                   :column nil))))))

(defun lex-number (lexer)
  (check-type lexer lexer)
  (let ((c (next lexer)))
    (if (digit-char-p  c)
        (progn
          (vector-push-extend c (lexer-strbuf lexer))
          (lex-number lexer))
        (let ((buf (extract-and-clear-strbuf lexer)))
          (backtrack lexer c)
          (handler-case (values 'number (parse-integer buf))
            (parse-error () (error 'invalid-digit
                                   :character c
                                   :line nil
                                   :column nil)))))))

(defun lex-string-debug (str)
  (with-input-from-string (inp str)
    (let* ((l (make-lexer inp))
           (lexit (lex l)))
      (labels ((f ()
                 (multiple-value-bind (lexeme datum) (funcall lexit)
                   (when lexeme
                     (cons (cons lexeme datum) (f))))))
        (f)))))
