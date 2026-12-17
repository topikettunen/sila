;;;; Package definition for the Sila compiler.

(in-package #:cl-user)

(defpackage #:sila
  (:use #:cl)
  (:export
   ;; Lexer
   #:lex
   #:token
   #:token-p
   #:token-kind
   #:token-literal
   #:token-line
   #:token-column
   #:lexer-error
   #:lexer-error-message
   #:lexer-error-line
   #:lexer-error-column
   #:lexer-error-source-line
   ;; Parser
   #:parse
   #:parse-program
   #:ast-to-sexp
   #:ast-node-integer-literal
   #:ast-node-integer-literal-p
   #:ast-node-integer-literal-value
   #:ast-node-integer-literal-token
   #:ast-node-strand
   #:ast-node-strand-p
   #:ast-node-strand-elements
   #:ast-node-primitive
   #:ast-node-primitive-p
   #:ast-node-primitive-glyph
   #:ast-node-primitive-token
   #:ast-node-monadic
   #:ast-node-monadic-p
   #:ast-node-monadic-function
   #:ast-node-monadic-argument
   #:ast-node-dyadic
   #:ast-node-dyadic-p
   #:ast-node-dyadic-function
   #:ast-node-dyadic-left
   #:ast-node-dyadic-right
   #:ast-node-program
   #:ast-node-program-p
   #:ast-node-program-body
   #:parser-error
   #:parser-error-message
   #:parser-error-token
   ;; Assembler
   #:instruction
   #:instruction-p
   #:make-instruction
   #:instruction-mnemonic
   #:instruction-operands
   #:memory-operand
   #:make-memory-operand
   #:format-instruction
   #:encode-instruction
   #:assemble
   ;; Mach-O
   #:macho-executable
   ;; Codegen
   #:emit-code
   #:emit-machine-code
   #:codegen-error
   #:codegen-error-message
   #:codegen-error-token
   ;; Driver
   #:compile-to-assembly
   #:compile-executable))
