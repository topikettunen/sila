;;;; Tests for the AArch64 macOS code generator.

(in-package #:sila/tests)

(defun assembly (source)
  "Return the assembly for SOURCE, without annotations, as a list of lines with
leading whitespace removed."
  (with-input-from-string (in (compile-to-assembly source :annotate nil))
    (loop for line = (read-line in nil)
          while line
          collect (string-left-trim '(#\Space #\Tab) line))))

(defun main-with-body (&rest body)
  "Expected lines of assembly for a program whose `_main' body is BODY."
  (append '(".text"
            ".globl _main"
            ".p2align 2"
            "_main:"
            "stp x29, x30, [sp, #-16]!"
            "mov x29, sp")
          body
          '("ldp x29, x30, [sp], #16"
            "ret")))

(defun codegen-error-position (source)
  "Compile SOURCE, which must be unsupported, and return the error's (LINE COL)."
  (handler-case (progn (assembly source) nil)
    (codegen-error (e)
      (let ((token (codegen-error-token e)))
        (list (token-line token) (token-column token))))))

(deftest test-codegen-literals
  (testing "Empty program returns 0"
    (ok (equal (assembly "")
                 (main-with-body "mov x0, #0"))))
  (testing "Small integer"
    (ok (equal (assembly "42")
                 (main-with-body "mov x0, #42")))
    (ok (equal (assembly "65535")
                 (main-with-body "mov x0, #65535"))))
  (testing "Integer wider than 16 bits uses MOVZ and MOVK"
    (ok (equal (assembly "65536")
                 (main-with-body "movz x0, #1, lsl #16")))
    (ok (equal (assembly "4886718345") ; #x123456789
                 (main-with-body "movz x0, #26505, lsl #0"
                                 "movk x0, #9029, lsl #16"
                                 "movk x0, #1, lsl #32"))))
  (testing "Largest Int"
    (ok (equal (assembly "9223372036854775807")
                 (main-with-body "movz x0, #65535, lsl #0"
                                 "movk x0, #65535, lsl #16"
                                 "movk x0, #65535, lsl #32"
                                 "movk x0, #32767, lsl #48")))))

(deftest test-codegen-addition
  (testing "Right argument is evaluated first"
    (ok (equal (assembly "1 + 2")
                 (main-with-body "mov x0, #2"
                                 "str x0, [sp, #-16]!"
                                 "mov x0, #1"
                                 "ldr x1, [sp], #16"
                                 "add x0, x0, x1"))))
  (testing "Chained addition"
    (ok (equal (assembly "1 + 2 + 3")
                 (main-with-body "mov x0, #3"
                                 "str x0, [sp, #-16]!"
                                 "mov x0, #2"
                                 "ldr x1, [sp], #16"
                                 "add x0, x0, x1"
                                 "str x0, [sp, #-16]!"
                                 "mov x0, #1"
                                 "ldr x1, [sp], #16"
                                 "add x0, x0, x1")))))

(deftest test-codegen-errors
  (testing "Unsupported constructs signal CODEGEN-ERROR"
    (ok (signals (assembly "1 2") 'codegen-error))
    (ok (signals (assembly "+ 1") 'codegen-error))
    (ok (signals (assembly "1 2 + 3") 'codegen-error)))
  (testing "Integer literal too large for Int"
    (ok (signals (assembly "9223372036854775808") 'codegen-error)))
  (testing "Errors point at the offending token"
    (ok (equal (codegen-error-position "+ 1") '(1 1)))
    (ok (equal (codegen-error-position "1 + 2 3") '(1 5)))))

(defun compile-and-run (source)
  "Compile SOURCE to a temporary executable, run it and return its exit code."
  (uiop:with-temporary-file (:pathname executable)
    (compile-executable source executable)
    (nth-value 2 (uiop:run-program (list (uiop:native-namestring executable))
                                   :ignore-error-status t))))

#+(and darwin arm64)
(deftest test-compile-and-run
  (testing "Literals"
    (ok (= (compile-and-run "") 0))
    (ok (= (compile-and-run "42") 42)))
  (testing "Addition"
    (ok (= (compile-and-run "1 + 2") 3))
    (ok (= (compile-and-run "1 + 2 + 3") 6))
    (ok (= (compile-and-run "10+20+30+40") 100)))
  (testing "Exit code is the value modulo 256"
    (ok (= (compile-and-run "100 + 200") 44))
    (ok (= (compile-and-run "65536 + 1") 1))))
