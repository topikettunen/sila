;;;; Code generator: turns an abstract syntax tree into AArch64 assembly for
;;;; macOS.

(in-package #:sila)

(defstruct (annotation (:copier nil))
  "A comment describing the instructions that follow it. DEPTH is its nesting
level and TEXT what it says."
  (depth (alexandria:required-argument :depth) :type (integer 0) :read-only t)
  (text (alexandria:required-argument :text) :type string :read-only t))

(defvar *instructions* nil
  "Lines emitted so far, in reverse order. Each line is an `instruction' or an
`annotation'.")

(defvar *stack-depth* 0
  "Number of values currently pushed to the stack.")

(defvar *annotation-depth* 0
  "Nesting depth of the current annotation group.")

(defun emit (mnemonic &rest operands)
  "Emit one instruction with MNEMONIC and OPERANDS."
  (push (make-instruction :mnemonic mnemonic :operands operands)
        *instructions*))

(defun pre-index (base offset)
  "Return the address BASE + OFFSET, with BASE updated before the access."
  (make-memory-operand :base base :offset offset :mode :pre-index))

(defun post-index (base offset)
  "Return the address BASE, with BASE updated by OFFSET after the access."
  (make-memory-operand :base base :offset offset :mode :post-index))

(defun annotate (control &rest args)
  "Emit an annotation, formatted from CONTROL and ARGS, that describes the
instructions after it. Annotations are only written to the output when
enabled."
  (push (make-annotation :depth *annotation-depth*
                         :text (apply #'format nil control args))
        *instructions*))

(defmacro with-annotation ((control &rest args) &body body)
  "Emit an annotation for the instructions BODY emits. Annotations inside BODY
are nested one level deeper."
  `(progn
     (annotate ,control ,@args)
     (let ((*annotation-depth* (1+ *annotation-depth*)))
       ,@body)))

(defun token-position (token)
  "Return the position of TOKEN as \"LINE:COLUMN\"."
  (format nil "~d:~d" (token-line token) (token-column token)))

(defun emit-push ()
  "Push x0. Each slot is 16 bytes because sp must stay 16-byte aligned."
  (incf *stack-depth*)
  (emit :str :x0 (pre-index :sp -16)))

(defun emit-pop (register)
  "Pop the top of the stack into REGISTER."
  (assert (plusp *stack-depth*) () "Stack underflow in codegen.")
  (decf *stack-depth*)
  (emit :ldr register (post-index :sp 16)))

(defconstant +int-min+ (- (expt 2 63))
  "Smallest value of Sila's Int (I64).")

(defconstant +int-max+ (1- (expt 2 63))
  "Largest value of Sila's Int (I64).")

(defun emit-load-immediate (value token)
  "Load the integer VALUE into x0. Values that don't fit in 16 bits are built
from 16-bit chunks with MOVZ and MOVK. Signals `codegen-error' at TOKEN if
VALUE doesn't fit in Int."
  (unless (<= +int-min+ value +int-max+)
    (codegen-error token "Integer literal ~d doesn't fit in Int (I64)." value))
  (if (<= 0 value #xffff)
      (emit :mov :x0 value)
      (let* ((bits (ldb (byte 64 0) value)) ; two's complement
             (chunks (loop for shift from 0 below 64 by 16
                           for chunk = (ldb (byte 16 shift) bits)
                           unless (zerop chunk)
                             collect (cons chunk shift))))
        (with-annotation ("load ~d (~a) in 16-bit chunks"
                          value (token-position token))
          (loop for (chunk . shift) in chunks
                for first = t then nil
                do (emit (if first :movz :movk) :x0 chunk shift))))))

(defun primitive-glyph (node)
  "Return the glyph of NODE. Signals `codegen-error' unless NODE is a primitive
function."
  (unless (ast-node-primitive-p node)
    (codegen-error nil "Only primitive functions are supported yet."))
  (ast-node-primitive-glyph node))

(defun generate-dyadic (node)
  "Emit instructions that leave the value of the dyadic application NODE in x0.
The right argument is evaluated first and kept on the stack. Signals
`codegen-error' for functions that aren't supported yet."
  (let* ((function (ast-node-dyadic-function node))
         (glyph (primitive-glyph function))
         (token (ast-node-primitive-token function)))
    (with-annotation ("dyadic ~a (~a)" glyph (token-position token))
      (with-annotation ("right argument, pushed")
        (generate-expression (ast-node-dyadic-right node))
        (emit-push))
      (with-annotation ("left argument")
        (generate-expression (ast-node-dyadic-left node)))
      (with-annotation ("pop right argument and apply ~a" glyph)
        (emit-pop :x1)
        (cond ((string= glyph "+")
               (emit :add :x0 :x0 :x1))
              (t
               (codegen-error token "Dyadic ~s is not supported yet."
                              glyph)))))))

(defun generate-expression (node)
  "Emit instructions that leave the value of NODE in x0. Signals
`codegen-error' for constructs that aren't supported yet."
  (etypecase node
    (ast-node-integer-literal
     (emit-load-immediate (ast-node-integer-literal-value node)
                          (ast-node-integer-literal-token node)))
    (ast-node-dyadic
     (generate-dyadic node))
    (ast-node-monadic
     (let ((function (ast-node-monadic-function node)))
       (codegen-error (and (ast-node-primitive-p function)
                           (ast-node-primitive-token function))
                      "Monadic functions are not supported yet.")))
    (ast-node-strand
     (codegen-error (ast-node-integer-literal-token
                     (first (ast-node-strand-elements node)))
                    "Arrays are not supported yet."))))

(defun generate-program (program)
  "Return the instructions and annotations of `_main' for PROGRAM, in order.
Signals `codegen-error' for constructs that aren't supported yet."
  (let ((*instructions* nil)
        (*stack-depth* 0)
        (*annotation-depth* 0))
    (with-annotation ("prologue: save frame pointer and link register")
      (emit :stp :x29 :x30 (pre-index :sp -16))
      (emit :mov :x29 :sp))
    (let ((body (ast-node-program-body program)))
      (if (endp body)
          (with-annotation ("empty program returns 0")
            (emit :mov :x0 0))
          (dolist (node body)
            (generate-expression node))))
    (with-annotation
        ("epilogue: restore frame pointer and link register, return x0")
      (emit :ldp :x29 :x30 (post-index :sp 16))
      (emit :ret))
    (assert (zerop *stack-depth*) () "Unbalanced stack in codegen.")
    (reverse *instructions*)))

(defun format-line (line indent annotate)
  "Return LINE, an `instruction' or an `annotation', as a line of assembly
indented by INDENT. Return NIL for an annotation when ANNOTATE is false."
  (etypecase line
    (instruction
     (concatenate 'string indent (format-instruction line)))
    (annotation
     (when annotate
       (format nil "~a// ~a~a"
               indent
               (make-string (* 2 (annotation-depth line))
                            :initial-element #\Space)
               (annotation-text line))))))

(defun emit-code (program &key (stream nil) (indent "  ") (annotate nil))
  "Emit AArch64 macOS assembly for PROGRAM, an `ast-node-program'. Writes to
STREAM, or returns a string when STREAM is NIL. When ANNOTATE is true, groups
of instructions are preceded by comments saying what they do, nested to show
structure. Signals `codegen-error' for constructs that aren't supported yet."
  (check-type program ast-node-program)
  (format stream "~{~a~%~}"
          (append
           (mapcar (lambda (directive)
                     (concatenate 'string indent directive))
                   '(".text"
                     ".globl _main"
                     ".p2align 2"))
           '("_main:")
           (loop for line in (generate-program program)
                 for formatted = (format-line line indent annotate)
                 when formatted
                   collect formatted))))

(defun emit-machine-code (program)
  "Return the machine code for PROGRAM, an `ast-node-program', as a vector of
octets. The code is the body of `_main', starting at its first octet. Signals
`codegen-error' for constructs that aren't supported yet."
  (check-type program ast-node-program)
  (assemble (remove-if-not #'instruction-p (generate-program program))))

(define-condition codegen-error (error)
  ((message :initarg :message
            :reader codegen-error-message)
   (token :initarg :token
          :initform nil
          :reader codegen-error-token))
  (:report (lambda (condition stream)
             (let ((token (codegen-error-token condition)))
               (if token
                   (format stream "Codegen error at ~d:~d: ~a"
                           (token-line token)
                           (token-column token)
                           (codegen-error-message condition))
                   (format stream "Codegen error: ~a"
                           (codegen-error-message condition))))))
  (:documentation
   "Condition for when the code generator encounters something it can't
compile yet."))

(defun codegen-error (token message &rest args)
  "Signal `codegen-error' at TOKEN, which may be NIL. MESSAGE and ARGS are a
format control string and its arguments."
  (error 'codegen-error
         :token token
         :message (apply #'format nil message args)))
