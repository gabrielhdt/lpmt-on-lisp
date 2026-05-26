(in-package :lpmt-on-lisp.dk)

(defun whitespacep (c)
  (check-type c character)
  (case c
    (#\Space t)
    (#\Newline t)
    (#\Tab t)
    (otherwise nil)))

(defun identifier-char-p (c)
  (check-type c character)
  (or (and (char<= #\0 c) (char>= c #\9))
      (and (char<= #\A c) (char>= c #\Z))
      (and (char<= #\a c) (char>= c #\z))
      (member c
              '(#\_ #\? #\' #\+ #\* #\~ #\& #\^ #\@ #\= #\$ #\% #\/ #\< #\| #\- #\\ #\>))))

(defstruct (lexer (:constructor make-lexer (src)))
  (src nil :read-only t)
  lookahead
  (strbuf "" :type string))

(defun next (lexer &optional (eof-error-p t))
  (check-type lexer lexer)
  (let ((lah (lexer-lookahead lexer)))
    (if lah
        (progn
          (setf (lexer-lookahead lexer) nil)
          lah)
        (read-char (lexer-src lexer) eof-error-p 'eof))))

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
  (lambda ()
    (let ((c (next lexer nil)))
      (cond
        ((and (symbolp c) (eq c 'eof))
         (values nil nil))
        ((char= #\( c) 
         (case (peek lexer)
           (#\;
            (next lexer)                ;consume semicolon
            (lex-comment lexer))
           (otherwise (values '|(| nil))))
        ((char= #\) c) (values '|)| nil))
        ((char= c #\[) (values '|[| nil))
        ((char= c #\]) (values '|]| nil))
        ((char= c #\{)
         (case (peek lexer)
           (#\| (lex-moustache lexer))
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
           (#\= (values '|==| nil))
           (#\> (values '=> nil))
           (otherwise (error "Invalid character after ="))))
        ((whitespacep c)
         (lex lexer))
        ((identifier-char-p c)
         (vector-push c (lexer-strbuf lexer))
         (lex-identifier lexer))))))

(defun lex-identifier (lexer)
  (check-type lexer lexer)
  (let ((c (next lexer)))
    (cond
      ((identifier-char-p c)
       (vector-push c (lexer-strbuf lexer))
       (lex-identifier lexer))
      ((whitespacep c)
       (values '|ident|
               (prog1 (reverse (copy-array (lexer-strbuf lexer)))
                 (setf (lexer-strbuf lexer) "")))))))

(defun lex-moustache (lexer)
  "Lex an identifier of the form {|foo bar|}"
  (check-type lexer lexer)
  (case (next lexer)
    (#\| (case (peek lexer)
           (#\} (prog1 (values '|ident| (copy-array (lexer-strbuf lexer)))
                  (setf (lexer-strbuf lexer) "")))
           (otherwise
            (next lexer)                ;consume character
            (vector-push #\| (lexer-strbuf lexer))
            (lex-moustache lexer))))
    (otherwise (vector-push #\| (lexer-strbuf lexer)))))

(defun lex-comment (lexer &optional (depth 0))
  (check-type lexer lexer)
  (case (next lexer)
    (#\; (case (next lexer)
           (#\) (if (zerop depth)
                    (lex lexer)
                    (lex-comment lexer (1- depth))))))
    (#\( (case (next lexer)
           (#\; (lex-comment lexer (1+ depth)))
           (otherwise (lex-comment lexer depth))))
    (otherwise (lex-comment lexer depth))))

(defun lex-command (lexer)
  (check-type lexer lexer)
  (let ((c (next lexer)))
    (case c
      (#\. (values '|unknown-command| nil) )
      (otherwise (lex-command lexer)))))

;; To test the lexer
;; (setf instr (make-input-from-string "[[]]"))
;; (setf lexer (make-lexer instr))
;; (setf lfun (lex lexer))
;; (funcall lfun)
