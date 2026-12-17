;;;; Assembler: encodes AArch64 instructions into machine code.

(in-package #:sila)

(alexandria:define-constant +registers+
    '(:x0 :x1 :x2 :x3 :x4 :x5 :x6 :x7 :x8 :x9 :x10 :x11 :x12 :x13 :x14 :x15
      :x16 :x17 :x18 :x19 :x20 :x21 :x22 :x23 :x24 :x25 :x26 :x27 :x28 :x29
      :x30 :sp)
  :test #'equal
  :documentation "General-purpose 64-bit registers, in encoding order. :SP is
register number 31.")

(defun registerp (object)
  "Predicate for register keywords such as :X0 and :SP."
  (and (member object +registers+) t))

(defun register-number (register)
  "Return the encoding number of REGISTER."
  (assert (registerp register) () "Not a register: ~s." register)
  (position register +registers+))

(defstruct (memory-operand (:copier nil))
  "A memory address: BASE register plus OFFSET bytes. MODE is :PRE-INDEX
\(update BASE before the access) or :POST-INDEX (update it after)."
  (base (alexandria:required-argument :base) :type keyword :read-only t)
  (offset 0 :type integer :read-only t)
  (mode (alexandria:required-argument :mode)
   :type (member :pre-index :post-index) :read-only t))

(defstruct (instruction (:copier nil))
  "An AArch64 instruction: a MNEMONIC keyword and its OPERANDS, which are
registers, integers or `memory-operand's."
  (mnemonic (alexandria:required-argument :mnemonic)
   :type keyword :read-only t)
  (operands nil :type list :read-only t))

(defun format-operand (operand)
  "Return OPERAND in assembly syntax."
  (etypecase operand
    (keyword
     (string-downcase (symbol-name operand)))
    (integer
     (format nil "#~d" operand))
    (memory-operand
     (let ((base (format-operand (memory-operand-base operand)))
           (offset (memory-operand-offset operand)))
       (ecase (memory-operand-mode operand)
         (:pre-index (format nil "[~a, #~d]!" base offset))
         (:post-index (format nil "[~a], #~d" base offset)))))))

(defun format-instruction (instruction)
  "Return INSTRUCTION in assembly syntax, e.g. \"add x0, x0, x1\"."
  (let ((mnemonic (string-downcase
                   (symbol-name (instruction-mnemonic instruction))))
        (operands (instruction-operands instruction)))
    (case (instruction-mnemonic instruction)
      ((:movz :movk)
       (destructuring-bind (register immediate shift) operands
         (format nil "~a ~a, ~a, lsl #~d" mnemonic
                 (format-operand register) (format-operand immediate) shift)))
      (t
       (format nil "~a~@[ ~{~a~^, ~}~]" mnemonic
               (mapcar #'format-operand operands))))))

(defun signed-field (value bits)
  "Return VALUE as a BITS-wide two's complement field."
  (assert (<= (- (ash 1 (1- bits))) value (1- (ash 1 (1- bits)))) ()
          "~d doesn't fit in a signed ~d-bit field." value bits)
  (ldb (byte bits 0) value))

(defun unsigned-field (value bits)
  "Return VALUE, checked to fit in BITS unsigned bits."
  (assert (<= 0 value (1- (ash 1 bits))) ()
          "~d doesn't fit in an unsigned ~d-bit field." value bits)
  value)

(defun general-register-number (register)
  "Return the encoding number of REGISTER, which must not be :SP."
  (assert (not (eq register :sp)) () "SP is not allowed here.")
  (register-number register))

(defun encode-move-wide (opcode rd immediate shift)
  "Encode MOVZ or MOVK, selected by OPCODE, of the 16-bit IMMEDIATE shifted
left by SHIFT bits into RD."
  (assert (member shift '(0 16 32 48)) () "Invalid MOVZ/MOVK shift ~d." shift)
  (logior opcode
          (ash (floor shift 16) 21)
          (ash (unsigned-field immediate 16) 5)
          (general-register-number rd)))

(defun encode-mov (rd source)
  "Encode MOV RD, SOURCE. SOURCE is a register or a 16-bit unsigned
immediate."
  (cond ((integerp source)
         (encode-move-wide #xd2800000 rd source 0))
        ((or (eq rd :sp) (eq source :sp))
         ;; ADD rd, source, #0
         (logior #x91000000 (ash (register-number source) 5)
                 (register-number rd)))
        (t
         ;; ORR rd, xzr, source
         (logior #xaa0003e0 (ash (general-register-number source) 16)
                 (general-register-number rd)))))

(defun encode-load-store (opcode rt address)
  "Encode a 64-bit LDR or STR, selected by OPCODE, of RT at the pre- or
post-indexed ADDRESS."
  (logior opcode
          (ecase (memory-operand-mode address)
            (:pre-index #xc00)
            (:post-index #x400))
          (ash (signed-field (memory-operand-offset address) 9) 12)
          (ash (register-number (memory-operand-base address)) 5)
          (general-register-number rt)))

(defun encode-load-store-pair (opcode rt1 rt2 address)
  "Encode a 64-bit LDP or STP, selected by OPCODE, of RT1 and RT2 at the pre-
or post-indexed ADDRESS."
  (let ((offset (memory-operand-offset address)))
    (assert (zerop (mod offset 8)) ()
            "LDP/STP offset ~d is not a multiple of 8." offset)
    (logior opcode
            (ecase (memory-operand-mode address)
              (:pre-index #x01000000)
              (:post-index 0))
            (ash (signed-field (floor offset 8) 7) 15)
            (ash (general-register-number rt2) 10)
            (ash (register-number (memory-operand-base address)) 5)
            (general-register-number rt1))))

(defun encode-instruction (instruction)
  "Return the 32-bit machine word for INSTRUCTION."
  (let ((operands (instruction-operands instruction)))
    (ecase (instruction-mnemonic instruction)
      (:add
       (destructuring-bind (rd rn rm) operands
         (logior #x8b000000
                 (ash (general-register-number rm) 16)
                 (ash (general-register-number rn) 5)
                 (general-register-number rd))))
      (:mov
       (destructuring-bind (rd source) operands
         (encode-mov rd source)))
      (:movz
       (destructuring-bind (rd immediate shift) operands
         (encode-move-wide #xd2800000 rd immediate shift)))
      (:movk
       (destructuring-bind (rd immediate shift) operands
         (encode-move-wide #xf2800000 rd immediate shift)))
      (:str
       (destructuring-bind (rt address) operands
         (encode-load-store #xf8000000 rt address)))
      (:ldr
       (destructuring-bind (rt address) operands
         (encode-load-store #xf8400000 rt address)))
      (:stp
       (destructuring-bind (rt1 rt2 address) operands
         (encode-load-store-pair #xa8800000 rt1 rt2 address)))
      (:ldp
       (destructuring-bind (rt1 rt2 address) operands
         (encode-load-store-pair #xa8c00000 rt1 rt2 address)))
      (:ret
       (assert (endp operands) () "RET takes no operands here.")
       #xd65f03c0))))

(defun assemble (instructions)
  "Return the machine code for INSTRUCTIONS as a vector of octets, each
instruction a little-endian 32-bit word."
  (let ((code (make-array (* 4 (length instructions))
                          :element-type '(unsigned-byte 8))))
    (loop for instruction in instructions
          for offset from 0 by 4
          do (let ((word (encode-instruction instruction)))
               (dotimes (i 4)
                 (setf (aref code (+ offset i))
                       (ldb (byte 8 (* 8 i)) word)))))
    code))
