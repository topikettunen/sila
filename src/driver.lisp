;;;; Driver: runs the compiler phases and assembles the result.

(in-package #:sila)

(defun compile-to-assembly (source &key (stream nil) (annotate nil))
  "Lex, parse and generate assembly for the SOURCE string. See `emit-code' for
STREAM and ANNOTATE. Signals `lexer-error', `parser-error' or `codegen-error'
on invalid input."
  (emit-code (parse source) :stream stream :annotate annotate))

(defun write-octets (octets path)
  "Write the vector OCTETS to the file at PATH, replacing it if it exists."
  (with-open-file (out path :direction :output
                            :element-type '(unsigned-byte 8)
                            :if-exists :supersede)
    (write-sequence octets out)))

(defun compile-executable (source output)
  "Compile the SOURCE string into an executable at OUTPUT and return OUTPUT.
The machine code and the Mach-O file are produced without external tools;
only the ad hoc code signature comes from `codesign'. Signals `lexer-error',
`parser-error' or `codegen-error' on invalid input, and
`uiop:subprocess-error' if `chmod' or `codesign' fails."
  (let ((path (uiop:native-namestring output)))
    (write-octets (macho-executable (emit-machine-code (parse source))) path)
    (uiop:run-program (list "chmod" "755" path)
                      :output :string :error-output :string)
    (uiop:run-program (list "codesign" "--sign" "-" "--force" path)
                      :output :string :error-output :string)
    output))
