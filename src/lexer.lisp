;;;; Lexer: turns Sila source text into a list of tokens.

(in-package #:sila)

(deftype token-kind ()
  "Kind of a Sila token."
  '(member
    :number      ; integer literal, e.g. 42
    :primitive   ; primitive function glyph, e.g. +
    :eof))

(defstruct (token (:copier nil))
  "A lexical token: its KIND, the LITERAL text it was read from, and its
one-based LINE and COLUMN in the source."
  (kind (alexandria:required-argument :kind) :type token-kind :read-only t)
  (literal "" :type string :read-only t)
  (line 1 :type (integer 1) :read-only t)
  (column 1 :type (integer 1) :read-only t))

(defun ascii-digit-p (char)
  "Predicate for ASCII digits. Unlike `digit-char-p', this rejects non-ASCII
digits."
  (char<= #\0 char #\9))

(defun whitespacep (char)
  "Predicate for whitespace that separates tokens. Newlines are handled
separately because they advance the line counter."
  (member char '(#\Space #\Tab #\Return)))

(defun primitivep (char)
  "Predicate for primitive function glyphs."
  (char= char #\+))

(defun source-line-at (source line-start)
  "Return the line of SOURCE that starts at LINE-START, without its newline."
  (subseq source
          line-start
          (or (position #\Newline source :start line-start)
              (length source))))

(defun lex (source)
  "Turn the SOURCE string into a list of tokens. The last token is always of
kind :EOF. Signals `lexer-error' on invalid input."
  (check-type source string)
  (let ((tokens nil)
        (pos 0)
        (line 1)
        (line-start 0)
        (len (length source)))
    (labels ((column ()
               (1+ (- pos line-start)))
             (emit (kind literal)
               (push (make-token :kind kind
                                 :literal literal
                                 :line line
                                 :column (column))
                     tokens))
             (lex-number ()
               (let ((end (or (position-if-not #'ascii-digit-p source
                                               :start pos)
                              len)))
                 (emit :number (subseq source pos end))
                 (setf pos end)))
             (lex-primitive ()
               (emit :primitive (string (char source pos)))
               (incf pos))
             (lex-error (char)
               (error 'lexer-error
                      :message (format nil "Unexpected character ~s."
                                       (string char))
                      :line line
                      :column (column)
                      :source-line (source-line-at source line-start))))
      (loop while (< pos len)
            do (let ((char (char source pos)))
                 (cond ((char= char #\Newline)
                        (incf pos)
                        (incf line)
                        (setf line-start pos))
                       ((whitespacep char)
                        (incf pos))
                       ((ascii-digit-p char)
                        (lex-number))
                       ((primitivep char)
                        (lex-primitive))
                       (t
                        (lex-error char)))))
      (emit :eof "")
      (nreverse tokens))))

(define-condition lexer-error (error)
  ((message :initarg :message
            :reader lexer-error-message)
   (line :initarg :line
         :reader lexer-error-line)
   (column :initarg :column
           :reader lexer-error-column)
   (source-line :initarg :source-line
                :reader lexer-error-source-line))
  (:report (lambda (condition stream)
             (format-lexer-error stream condition)))
  (:documentation "Condition for when the lexer encounters an invalid token."))

(defun format-lexer-error (stream condition)
  "Print lexer error in format like:

Lexer error at 1:5: Unexpected character \"a\".

1 + a
    ^
"
  (format stream "Lexer error at ~d:~d: ~a~%~%~a~%~a^"
          (lexer-error-line condition)
          (lexer-error-column condition)
          (lexer-error-message condition)
          (lexer-error-source-line condition)
          (make-string (1- (lexer-error-column condition))
                       :initial-element #\Space)))
