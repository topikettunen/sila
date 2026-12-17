;;;; Tests for the parser.

(in-package #:sila/tests)

(defun parse-sexp (source)
  "Parse SOURCE and return the program as an s-expression."
  (ast-to-sexp (parse source)))

(defun parser-error-position (source)
  "Parse SOURCE, which must be invalid, and return the error's (LINE COL)."
  (handler-case (progn (parse source) nil)
    (parser-error (e)
      (let ((token (parser-error-token e)))
        (list (token-line token) (token-column token))))))

(deftest test-parse-empty
  (testing "Empty program has no body"
    (ok (equal (parse-sexp "") '(:program)))
    (ok (equal (parse-sexp "   ") '(:program)))))

(deftest test-parse-literals
  (testing "Single integer"
    (ok (equal (parse-sexp "1") '(:program 1)))
    (ok (equal (parse-sexp "12345") '(:program 12345))))
  (testing "Leading zeros are parsed away"
    (ok (equal (parse-sexp "007") '(:program 7))))
  (testing "Juxtaposed integers form a strand"
    (ok (equal (parse-sexp "1 2 3") '(:program (:strand 1 2 3))))))

(deftest test-parse-dyadic-addition
  (testing "Simple addition"
    (ok (equal (parse-sexp "1 + 2")
               '(:program (:dyadic "+" 1 2))))
    (ok (equal (parse-sexp "1+2")
               '(:program (:dyadic "+" 1 2)))))
  (testing "Chained addition is right to left"
    (ok (equal (parse-sexp "1 + 2 + 3")
               '(:program (:dyadic "+" 1 (:dyadic "+" 2 3))))))
  (testing "The left argument is only the strand before the function"
    (ok (equal (parse-sexp "1 2 3 + 10")
               '(:program (:dyadic "+" (:strand 1 2 3) 10)))))
  (testing "The right argument is everything after the function"
    (ok (equal (parse-sexp "1 + 2 3")
               '(:program (:dyadic "+" 1 (:strand 2 3)))))
    (ok (equal (parse-sexp "1 2 + 3 4 + 5")
               '(:program (:dyadic "+" (:strand 1 2)
                           (:dyadic "+" (:strand 3 4) 5))))))
  (testing "Newlines are ignored for now"
    (ok (equal (parse-sexp (format nil "1 +~%2"))
               '(:program (:dyadic "+" 1 2))))))

(deftest test-parse-monadic
  (testing "Function with no left argument is monadic"
    (ok (equal (parse-sexp "+ 1")
               '(:program (:monadic "+" 1))))
    (ok (equal (parse-sexp "+ 1 2")
               '(:program (:monadic "+" (:strand 1 2))))))
  (testing "Monadic inside a dyadic right argument"
    (ok (equal (parse-sexp "1 + + 2")
               '(:program (:dyadic "+" 1 (:monadic "+" 2))))))
  (testing "Nested monadic"
    (ok (equal (parse-sexp "++1")
               '(:program (:monadic "+" (:monadic "+" 1)))))))

(deftest test-parse-nodes
  (testing "Nodes keep their tokens for source positions"
    (let* ((program (parse "1 + 23"))
           (node (first (ast-node-program-body program))))
      (ok (ast-node-dyadic-p node))
      (ok (= 3 (token-column (ast-node-primitive-token
                           (ast-node-dyadic-function node)))))
      (ok (= 5 (token-column (ast-node-integer-literal-token
                           (ast-node-dyadic-right node)))))
      (ok (= 23 (ast-node-integer-literal-value
                 (ast-node-dyadic-right node)))))))

(deftest test-parse-errors
  (testing "Missing arguments signal PARSER-ERROR"
    (ok (signals (parse "+") 'parser-error))
    (ok (signals (parse "1 +") 'parser-error))
    (ok (signals (parse "1 + +") 'parser-error)))
  (testing "Error is at the end of input"
    (ok (equal (parser-error-position "1 +") '(1 4)))
    (ok (equal (parser-error-position (format nil "1 +~%")) '(2 1))))
  (testing "Error report"
    (ok (equal (handler-case (progn (parse "1 +") nil)
                 (parser-error (e) (princ-to-string e)))
               "Parser error at 1:4: Unexpected end of input. Expected a value or a function.")))
  (testing "Token list must end in EOF"
    (ok (signals (parse-program nil) 'error))
    (ok (signals (parse-program (butlast (lex "1 + 2"))) 'error))))
