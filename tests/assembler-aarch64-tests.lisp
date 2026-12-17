;;;; Tests for the AArch64 assembler.

(in-package #:sila/tests)

(defun word (mnemonic &rest operands)
  "Encode the instruction MNEMONIC with OPERANDS."
  (encode-instruction (make-instruction :mnemonic mnemonic
                                        :operands operands)))

(defun text (mnemonic &rest operands)
  "Format the instruction MNEMONIC with OPERANDS as assembly."
  (format-instruction (make-instruction :mnemonic mnemonic
                                        :operands operands)))

(defun pre (base offset)
  "Return a pre-indexed address."
  (make-memory-operand :base base :offset offset :mode :pre-index))

(defun post (base offset)
  "Return a post-indexed address."
  (make-memory-operand :base base :offset offset :mode :post-index))

;; Expected words are what Apple's assembler produces for the same
;; instructions (checked with otool -t).
(deftest test-encode-instructions
  (testing "Frame setup and teardown"
    (ok (= (word :stp :x29 :x30 (pre :sp -16)) #xa9bf7bfd))
    (ok (= (word :mov :x29 :sp) #x910003fd))
    (ok (= (word :ldp :x29 :x30 (post :sp 16)) #xa8c17bfd))
    (ok (= (word :ret) #xd65f03c0)))
  (testing "Immediates"
    (ok (= (word :mov :x0 2) #xd2800040))
    (ok (= (word :movz :x0 1 16) #xd2a00020))
    (ok (= (word :movk :x0 #x2345 0) #xf28468a0)))
  (testing "Stack push and pop"
    (ok (= (word :str :x0 (pre :sp -16)) #xf81f0fe0))
    (ok (= (word :ldr :x1 (post :sp 16)) #xf84107e1)))
  (testing "Addition"
    (ok (= (word :add :x0 :x0 :x1) #x8b010000))))

(deftest test-encode-invalid-operands
  (testing "Out-of-range operands are internal errors"
    (ok (signals (word :mov :x0 65536) 'error))
    (ok (signals (word :movz :x0 1 8) 'error))
    (ok (signals (word :str :x0 (pre :sp 256)) 'error))
    (ok (signals (word :stp :x29 :x30 (pre :sp -12)) 'error))
    (ok (signals (word :add :x0 :sp :x1) 'error))
    (ok (signals (word :add :x0 :x0 :x99) 'error))))

(deftest test-format-instructions
  (testing "Assembly syntax"
    (ok (string= (text :stp :x29 :x30 (pre :sp -16))
                 "stp x29, x30, [sp, #-16]!"))
    (ok (string= (text :ldr :x1 (post :sp 16)) "ldr x1, [sp], #16"))
    (ok (string= (text :mov :x0 42) "mov x0, #42"))
    (ok (string= (text :movk :x0 9029 16) "movk x0, #9029, lsl #16"))
    (ok (string= (text :add :x0 :x0 :x1) "add x0, x0, x1"))
    (ok (string= (text :ret) "ret"))))

(deftest test-assemble
  (testing "Words are little-endian, in order"
    (ok (equalp (assemble (list (make-instruction :mnemonic :mov
                                                  :operands '(:x0 2))
                                (make-instruction :mnemonic :ret)))
                #(#x40 #x00 #x80 #xd2 #xc0 #x03 #x5f #xd6))))
  (testing "No instructions give no code"
    (ok (equalp (assemble nil) #()))))
