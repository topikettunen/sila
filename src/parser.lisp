;;;; Parser: turns a list of tokens into an abstract syntax tree.

(in-package #:sila)

(defstruct (ast-node-integer-literal (:copier nil))
  "An integer literal with its VALUE and the TOKEN it was read from."
  (value (alexandria:required-argument :value) :type integer :read-only t)
  (token (alexandria:required-argument :token) :type token :read-only t))

(defstruct (ast-node-strand (:copier nil))
  "Juxtaposed values forming an array, e.g. \"1 2 3\". A single value is never
wrapped in a strand."
  (elements (alexandria:required-argument :elements) :type list :read-only t))

(defstruct (ast-node-primitive (:copier nil))
  "A primitive function GLYPH, e.g. \"+\". Its meaning (add, flip, ...) depends
on valence and is decided after parsing."
  (glyph (alexandria:required-argument :glyph) :type string :read-only t)
  (token (alexandria:required-argument :token) :type token :read-only t))

(defstruct (ast-node-monadic (:copier nil))
  "A FUNCTION applied to one ARGUMENT on its right."
  (function (alexandria:required-argument :function) :read-only t)
  (argument (alexandria:required-argument :argument) :read-only t))

(defstruct (ast-node-dyadic (:copier nil))
  "A FUNCTION applied to a LEFT and a RIGHT argument."
  (function (alexandria:required-argument :function) :read-only t)
  (left (alexandria:required-argument :left) :read-only t)
  (right (alexandria:required-argument :right) :read-only t))

(defstruct (ast-node-program (:copier nil))
  "A whole program: the expressions in its BODY, in order."
  (body nil :type list :read-only t))

(defun ast-to-sexp (node)
  "Return NODE as an s-expression, for tests and debugging. For example
\"1 2 + 3\" becomes (:PROGRAM (:DYADIC \"+\" (:STRAND 1 2) 3))."
  (etypecase node
    (ast-node-integer-literal
     (ast-node-integer-literal-value node))
    (ast-node-strand
     (list* :strand (mapcar #'ast-to-sexp (ast-node-strand-elements node))))
    (ast-node-primitive
     (ast-node-primitive-glyph node))
    (ast-node-monadic
     (list :monadic
           (ast-to-sexp (ast-node-monadic-function node))
           (ast-to-sexp (ast-node-monadic-argument node))))
    (ast-node-dyadic
     (list :dyadic
           (ast-to-sexp (ast-node-dyadic-function node))
           (ast-to-sexp (ast-node-dyadic-left node))
           (ast-to-sexp (ast-node-dyadic-right node))))
    (ast-node-program
     (list* :program (mapcar #'ast-to-sexp (ast-node-program-body node))))))

(defun subject-token-p (token)
  "Predicate for tokens that start a value."
  (eq (token-kind token) :number))

(defun function-token-p (token)
  "Predicate for tokens that are a function."
  (eq (token-kind token) :primitive))

(defun parse-subject (tokens)
  "Parse a single value from TOKENS. Return the node and the remaining tokens.
Signals `parser-error' if TOKENS doesn't start with a value."
  (let ((token (first tokens)))
    (unless (subject-token-p token)
      (parser-error token "Expected a value."))
    (values (make-ast-node-integer-literal
             :value (parse-integer (token-literal token))
             :token token)
            (rest tokens))))

(defun parse-strand (tokens)
  "Parse one or more juxtaposed values from TOKENS. Return a strand, or the
value itself if there is only one, and the remaining tokens. Signals
`parser-error' if TOKENS doesn't start with a value."
  (let ((elements nil))
    (loop while (subject-token-p (first tokens))
          do (multiple-value-bind (node remaining)
                 (parse-subject tokens)
               (push node elements)
               (setf tokens remaining)))
    (when (endp elements)
      (parser-error (first tokens) "Expected a value."))
    (values (if (rest elements)
                (make-ast-node-strand :elements (nreverse elements))
                (first elements))
            tokens)))

(defun parse-function (tokens)
  "Parse a function from TOKENS. Return the node and the remaining tokens.
Signals `parser-error' if TOKENS doesn't start with a function."
  (let ((token (first tokens)))
    (unless (function-token-p token)
      (parser-error token "Expected a function."))
    (values (make-ast-node-primitive :glyph (token-literal token)
                                     :token token)
            (rest tokens))))

(defun parse-value-expr (tokens)
  "Parse a value expression from TOKENS, right to left: a function takes the
whole expression on its right as its argument. Return the node and the
remaining tokens. Signals `parser-error' on invalid input."
  (let ((token (first tokens)))
    (cond
      ;; function value-expr
      ((function-token-p token)
       (multiple-value-bind (function after-function)
           (parse-function tokens)
         (multiple-value-bind (argument after-argument)
             (parse-value-expr after-function)
           (values (make-ast-node-monadic :function function
                                          :argument argument)
                   after-argument))))
      ;; strand [ function value-expr ]
      ((subject-token-p token)
       (multiple-value-bind (left after-left)
           (parse-strand tokens)
         (if (function-token-p (first after-left))
             (multiple-value-bind (function after-function)
                 (parse-function after-left)
               (multiple-value-bind (right after-right)
                   (parse-value-expr after-function)
                 (values (make-ast-node-dyadic :function function
                                               :left left
                                               :right right)
                         after-right)))
             (values left after-left))))
      (t
       (parser-error token "Expected a value or a function.")))))

(defun parse-program (tokens)
  "Parse TOKENS, a list ending in an :EOF token, into an `ast-node-program'.
Signals `parser-error' on invalid input."
  (assert (and (consp tokens)
               (every #'token-p tokens)
               (eq (token-kind (alexandria:lastcar tokens)) :eof))
          ()
          "Expected a list of tokens ending in an :EOF token, got ~s." tokens)
  (let ((body nil))
    ;; A value-expr consumes everything it can, so for now this loops at
    ;; most once. Once the lexer emits newlines, they will separate
    ;; statements here.
    (loop until (eq (token-kind (first tokens)) :eof)
          do (multiple-value-bind (node remaining)
                 (parse-value-expr tokens)
               (push node body)
               (setf tokens remaining)))
    (make-ast-node-program :body (nreverse body))))

(defun parse (source)
  "Lex and parse the SOURCE string into an `ast-node-program'. Signals
`lexer-error' or `parser-error' on invalid input."
  (parse-program (lex source)))

(define-condition parser-error (error)
  ((message :initarg :message
            :reader parser-error-message)
   (token :initarg :token
          :reader parser-error-token))
  (:report (lambda (condition stream)
             (let ((token (parser-error-token condition)))
               (format stream "Parser error at ~d:~d: ~a"
                       (token-line token)
                       (token-column token)
                       (parser-error-message condition)))))
  (:documentation
   "Condition for when the parser encounters an unexpected token."))

(defun parser-error (token message)
  "Signal `parser-error' at TOKEN. End of input gets its own message."
  (error 'parser-error
         :token token
         :message (if (eq (token-kind token) :eof)
                      (format nil "Unexpected end of input. ~a" message)
                      (format nil "Unexpected ~s. ~a"
                              (token-literal token) message))))
