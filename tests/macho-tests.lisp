;;;; Tests for the Mach-O writer.

(in-package #:sila/tests)

(defun u32-at (octets offset)
  "Read a little-endian 32-bit integer from OCTETS at OFFSET."
  (let ((value 0))
    (dotimes (i 4)
      (setf value (logior value (ash (aref octets (+ offset i)) (* 8 i)))))
    value))

(defun load-command-offsets (octets)
  "Return the file offsets of the load commands in the Mach-O OCTETS."
  (loop repeat (u32-at octets 16)
        for offset = 32 then (+ offset size)
        for size = (u32-at octets (+ offset 4))
        collect offset))

(defun find-load-command (octets command)
  "Return the file offset of the first load command of type COMMAND."
  (find command (load-command-offsets octets)
        :key (lambda (offset) (u32-at octets offset))))

(deftest test-macho-header
  (let ((executable (macho-executable (make-array 8 :element-type
                                                  '(unsigned-byte 8)))))
    (testing "64-bit AArch64 executable"
      (ok (= (u32-at executable 0) #xfeedfacf))
      (ok (= (u32-at executable 4) #x0100000c))
      (ok (= (u32-at executable 12) 2)))
    (testing "Load commands fit the declared size"
      (ok (= (reduce #'+ (load-command-offsets executable)
                     :key (lambda (offset) (u32-at executable (+ offset 4))))
             (u32-at executable 20))))))

(deftest test-macho-code-placement
  (let* ((code (coerce #(1 2 3 4 5 6 7 8) '(vector (unsigned-byte 8))))
         (executable (macho-executable code))
         (entry (u32-at executable (+ (find-load-command executable
                                                         #x80000028)
                                      8))))
    (testing "LC_MAIN points at the code"
      (ok (equalp (subseq executable entry (+ entry 8)) code)))
    (testing "Code leaves room for a code signature load command"
      (ok (>= (- entry 32 (u32-at executable 20)) 16)))
    (testing "The file ends at a page boundary plus __LINKEDIT"
      (ok (zerop (mod (- (length executable) 8) #x4000))))))
