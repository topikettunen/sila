;;;; Tests for the lexer.

(in-package #:sila/tests)

(defun kinds-and-literals (source)
  "Lex SOURCE and return its tokens as a list of (KIND LITERAL)."
  (mapcar (lambda (token)
            (list (token-kind token) (token-literal token)))
          (lex source)))

(defun positions (source)
  "Lex SOURCE and return its tokens as a list of (LITERAL LINE COL)."
  (mapcar (lambda (token)
            (list (token-literal token) (token-line token) (token-column token)))
          (lex source)))

(defun lexer-error-position (source)
  "Lex SOURCE, which must be invalid, and return the error's (LINE COL)."
  (handler-case (progn (lex source) nil)
    (lexer-error (e)
      (list (lexer-error-line e) (lexer-error-column e)))))

(deftest test-lex-empty
  (testing "Empty source is only EOF"
    (ok (equal (kinds-and-literals "")
               '((:eof "")))))
  (testing "Whitespace-only source is only EOF"
    (ok (equal (kinds-and-literals "   ")
               '((:eof ""))))
    (ok (equal (kinds-and-literals (format nil " ~C ~%  " #\Tab))
               '((:eof ""))))))

(deftest test-lex-numbers
  (testing "Single digit"
    (ok (equal (kinds-and-literals "1")
               '((:number "1") (:eof "")))))
  (testing "Multiple digits"
    (ok (equal (kinds-and-literals "12345")
               '((:number "12345") (:eof "")))))
  (testing "Leading zeros are kept in the literal"
    (ok (equal (kinds-and-literals "007")
               '((:number "007") (:eof ""))))))

(deftest test-lex-addition
  (testing "Without whitespace"
    (ok (equal (kinds-and-literals "1+2")
               '((:number "1") (:primitive "+") (:number "2") (:eof "")))))
  (testing "With spaces"
    (ok (equal (kinds-and-literals "1 + 2")
               '((:number "1") (:primitive "+") (:number "2") (:eof ""))))
    (ok (equal (kinds-and-literals "  1   +2  ")
               '((:number "1") (:primitive "+") (:number "2") (:eof "")))))
  (testing "With tabs"
    (ok (equal (kinds-and-literals (format nil "1~C+~C2" #\Tab #\Tab))
               '((:number "1") (:primitive "+") (:number "2") (:eof "")))))
  (testing "Multi-digit operands"
    (ok (equal (kinds-and-literals "12+345")
               '((:number "12") (:primitive "+") (:number "345") (:eof "")))))
  (testing "Chained additions"
    (ok (equal (kinds-and-literals "1 + 2 + 3")
               '((:number "1") (:primitive "+")
                 (:number "2") (:primitive "+")
                 (:number "3") (:eof "")))))
  (testing "Across lines"
    (ok (equal (kinds-and-literals (format nil "1 +~%2"))
               '((:number "1") (:primitive "+") (:number "2") (:eof "")))))
  (testing "Lexer doesn't check grammar"
    (ok (equal (kinds-and-literals "++1")
               '((:primitive "+") (:primitive "+") (:number "1") (:eof ""))))))

(deftest test-lex-positions
  (testing "Columns are one-based"
    (ok (equal (positions "12 + 3")
               '(("12" 1 1) ("+" 1 4) ("3" 1 6) ("" 1 7)))))
  (testing "Lines are one-based and columns reset on a new line"
    (ok (equal (positions (format nil "1 +~%  2"))
               '(("1" 1 1) ("+" 1 3) ("2" 2 3) ("" 2 4)))))
  (testing "EOF after a trailing newline is at the start of the next line"
    (ok (equal (positions (format nil "1~%"))
               '(("1" 1 1) ("" 2 1))))))

(deftest test-lex-errors
  (testing "Unsupported characters signal LEXER-ERROR"
    (ok (signals (lex "1 - 2") 'lexer-error))
    (ok (signals (lex "1 + a") 'lexer-error))
    (ok (signals (lex "1 + 2;") 'lexer-error)))
  (testing "A number followed by a letter is an error at the letter"
    (ok (equal (lexer-error-position "12a") '(1 3))))
  (testing "Error position on later lines"
    (ok (equal (lexer-error-position (format nil "1 +~%2 * 3")) '(2 3))))
  (testing "Error report points at the offending character"
    (ok (equal (handler-case (progn (lex "1 + a") nil)
                 (lexer-error (e) (princ-to-string e)))
               (format nil "Lexer error at 1:5: Unexpected character \"a\".~%~%1 + a~%    ^"))))
  (testing "Non-string input is a type error"
    (ok (signals (lex 42) 'type-error))))
