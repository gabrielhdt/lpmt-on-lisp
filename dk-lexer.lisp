(in-package :lpmt-on-lisp.dk)

(defun whitespacep (c)
  (check-type c character)
  (case c
    (#\Space t)
    (#\Newline t)
    (#\Tab t)
    (otherwise nil)))

(defstruct (lexer (:constructor make-lexer (src)))
  (src nil :read-only t)
  lookahead)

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

(defun lex (lexer)
  (check-type lexer lexer)
  (lambda ()
    (case (next lexer nil)
      (#\( (lex-lpar lexer))
      (#\) (values '|)| nil))
      (#\[ (values '|[| nil))
      (#\] (values '|]| nil))
      (#\{ (lex-lbrace lexer))
      (#\} (values '|}| nil))
      (#\, (values '|,| nil))
      (#\. (values '|.| nil))
      (#\_ (values '|_| nil))
      (#\: (lex-col lexer))
      (#\# (lex-command lexer))
      (#\- (lex-- lexer))
      (#\= (lex-= lexer))
      ('eof (values nil nil)))))

(defun lex-col (lexer)
  (check-type lexer lexer)
  (let ((c (next lexer)))
    (case c
      (#\= '|:=| nil)
      (otherwise
       (if (whitespacep c)
           (values '|:| nil)
           (error "Invalid token ~a" c))))))

(defun lex-lpar (lexer)
  (check-type lexer lexer)
  (case (peek lexer)
    (#\;
     (next lexer)                       ;consume semicolon
     (lex-comment lexer))
    (otherwise (values '|(| nil))))

(defun lex-lbrace (lexer)
  (check-type lexer lexer)
  (case (peek lexer)
    (#\| (lex-moustache lexer))
    (otherwise (values '|{| nil))))

(defun lex-moustache (lexer)
  "Lex an identifier of the form {|foo bar|}"
  (error "not implemented"))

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

(defun lex-- (lexer)
  (check-type lexer lexer)
  (case (next lexer)
    (#\> (values '-> nil))
    (#\- (case (read-char (lexer-src lexer))
           (#\> (values '--> nil))
           (otherwise (error "Lexer error"))))
    (otherwise (error "Lexer error"))))

(defun lex-= (lexer)
  (check-type lexer lexer)
  (case (next lexer)
    (#\= (values '|==| nil))
    (#\> (values '=> nil))
    (otherwise (error "Invalid character after ="))))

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
