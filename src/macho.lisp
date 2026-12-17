;;;; Mach-O writer: wraps machine code in a macOS AArch64 executable.

(in-package #:sila)

(defconstant +page-size+ #x4000
  "Page size on macOS AArch64. Segments are aligned to it.")

(defconstant +text-base-address+ #x100000000
  "Virtual address of the __TEXT segment, above the 4 GiB __PAGEZERO.")

(defconstant +code-signature-reserve+ 64
  "Bytes left free after the load commands, so that `codesign' can add an
LC_CODE_SIGNATURE command.")

(defconstant +lc-segment-64+ #x19 "Load command for a 64-bit segment.")
(defconstant +lc-symtab+ #x2 "Load command for the symbol table.")
(defconstant +lc-dysymtab+ #xb "Load command for the dynamic symbol table.")
(defconstant +lc-load-dylinker+ #xe "Load command naming the dynamic linker.")
(defconstant +lc-load-dylib+ #xc "Load command for a linked dynamic library.")
(defconstant +lc-build-version+ #x32 "Load command for the target platform.")
(defconstant +lc-main+ #x80000028 "Load command for the entry point.")

(defun make-octet-buffer ()
  "Return an empty, growable vector of octets."
  (make-array 0 :element-type '(unsigned-byte 8) :adjustable t
                :fill-pointer 0))

(defun write-integer (buffer value size)
  "Append VALUE to BUFFER as a little-endian integer of SIZE octets."
  (dotimes (i size)
    (vector-push-extend (ldb (byte 8 (* 8 i)) value) buffer)))

(defun write-u32 (buffer value)
  "Append VALUE to BUFFER as a little-endian 32-bit integer."
  (write-integer buffer value 4))

(defun write-u64 (buffer value)
  "Append VALUE to BUFFER as a little-endian 64-bit integer."
  (write-integer buffer value 8))

(defun write-padded-string (buffer string size)
  "Append the ASCII STRING to BUFFER, padded with zeros to SIZE octets."
  (assert (< (length string) size) ()
          "~s doesn't fit in ~d octets." string size)
  (loop for char across string
        do (vector-push-extend (char-code char) buffer))
  (dotimes (i (- size (length string)))
    (vector-push-extend 0 buffer)))

(defun align (value alignment)
  "Round VALUE up to a multiple of ALIGNMENT."
  (* alignment (ceiling value alignment)))

(defmacro with-octet-buffer ((buffer) &body body)
  "Run BODY with BUFFER bound to an empty octet buffer and return its
contents."
  `(let ((,buffer (make-octet-buffer)))
     ,@body
     (coerce ,buffer '(simple-array (unsigned-byte 8) (*)))))

(defstruct (layout (:copier nil))
  "File offsets and sizes of an executable's parts."
  (text-offset 0 :type (integer 0) :read-only t)
  (text-size 0 :type (integer 0) :read-only t)
  (text-segment-size 0 :type (integer 0) :read-only t)
  (linkedit-offset 0 :type (integer 0) :read-only t)
  (linkedit-size 0 :type (integer 0) :read-only t))

(defun segment-command (name address vm-size file-offset file-size protection
                        &key section-name section-address section-size
                          section-offset)
  "Return an LC_SEGMENT_64 command for the segment NAME. When SECTION-NAME is
given, the segment holds one code section at SECTION-ADDRESS, SECTION-SIZE
octets long, starting at file offset SECTION-OFFSET."
  (with-octet-buffer (buffer)
    (write-u32 buffer +lc-segment-64+)
    (write-u32 buffer (if section-name 152 72))
    (write-padded-string buffer name 16)
    (write-u64 buffer address)
    (write-u64 buffer vm-size)
    (write-u64 buffer file-offset)
    (write-u64 buffer file-size)
    (write-u32 buffer protection)          ; maxprot
    (write-u32 buffer protection)          ; initprot
    (write-u32 buffer (if section-name 1 0)) ; nsects
    (write-u32 buffer 0)                   ; flags
    (when section-name
      (write-padded-string buffer section-name 16)
      (write-padded-string buffer name 16)
      (write-u64 buffer section-address)
      (write-u64 buffer section-size)
      (write-u32 buffer section-offset)
      (write-u32 buffer 2)                 ; align: 2^2
      (write-u32 buffer 0)                 ; reloff
      (write-u32 buffer 0)                 ; nreloc
      ;; S_ATTR_PURE_INSTRUCTIONS | S_ATTR_SOME_INSTRUCTIONS
      (write-u32 buffer #x80000400)
      (write-u32 buffer 0)                 ; reserved1
      (write-u32 buffer 0)                 ; reserved2
      (write-u32 buffer 0))))              ; reserved3

(defun load-commands (layout)
  "Return the load commands for an executable with LAYOUT, as a list of octet
vectors."
  (let ((text-offset (layout-text-offset layout))
        (linkedit-offset (layout-linkedit-offset layout))
        (linkedit-size (layout-linkedit-size layout)))
    (list
     (segment-command "__PAGEZERO" 0 +text-base-address+ 0 0 0)
     (segment-command "__TEXT" +text-base-address+
                      (layout-text-segment-size layout)
                      0 (layout-text-segment-size layout)
                      5                    ; read, execute
                      :section-name "__text"
                      :section-address (+ +text-base-address+ text-offset)
                      :section-size (layout-text-size layout)
                      :section-offset text-offset)
     (segment-command "__LINKEDIT"
                      (+ +text-base-address+ linkedit-offset)
                      (align linkedit-size +page-size+)
                      linkedit-offset linkedit-size
                      1)                   ; read
     (with-octet-buffer (buffer)
       (write-u32 buffer +lc-symtab+)
       (write-u32 buffer 24)
       (write-u32 buffer linkedit-offset)  ; symoff
       (write-u32 buffer 0)                ; nsyms
       (write-u32 buffer linkedit-offset)  ; stroff
       (write-u32 buffer linkedit-size))   ; strsize
     (with-octet-buffer (buffer)
       (write-u32 buffer +lc-dysymtab+)
       (write-u32 buffer 80)
       (dotimes (i 18)
         (write-u32 buffer 0)))
     (with-octet-buffer (buffer)
       (write-u32 buffer +lc-load-dylinker+)
       (write-u32 buffer 32)
       (write-u32 buffer 12)               ; name offset
       (write-padded-string buffer "/usr/lib/dyld" 20))
     (with-octet-buffer (buffer)
       (write-u32 buffer +lc-build-version+)
       (write-u32 buffer 24)
       (write-u32 buffer 1)                ; platform: macOS
       (write-u32 buffer #x000b0000)       ; minos: 11.0
       (write-u32 buffer #x000b0000)       ; sdk: 11.0
       (write-u32 buffer 0))               ; ntools
     (with-octet-buffer (buffer)
       (write-u32 buffer +lc-main+)
       (write-u32 buffer 24)
       (write-u64 buffer text-offset)      ; entryoff
       (write-u64 buffer 0))               ; stacksize: default
     (with-octet-buffer (buffer)
       (write-u32 buffer +lc-load-dylib+)
       (write-u32 buffer 56)
       (write-u32 buffer 24)               ; name offset
       (write-u32 buffer 2)                ; timestamp
       (write-u32 buffer #x00010000)       ; current version
       (write-u32 buffer #x00010000)       ; compatibility version
       (write-padded-string buffer "/usr/lib/libSystem.B.dylib" 32)))))

(defun compute-layout (code-size)
  "Return the `layout' of an executable whose machine code is CODE-SIZE
octets long."
  (let* ((commands-size (reduce #'+ (load-commands (make-layout))
                                :key #'length))
         (text-offset (align (+ 32 commands-size +code-signature-reserve+)
                             16))
         (text-segment-size (align (+ text-offset code-size) +page-size+)))
    (make-layout :text-offset text-offset
                 :text-size code-size
                 :text-segment-size text-segment-size
                 :linkedit-offset text-segment-size
                 ;; An empty string table: one zero byte, padded.
                 :linkedit-size 8)))

(defun macho-executable (code)
  "Return the octets of an unsigned macOS AArch64 executable whose entry point
is the start of CODE, a vector of octets. The entry point is called like a C
`main' and its return value becomes the exit code."
  (let* ((layout (compute-layout (length code)))
         (commands (load-commands layout))
         (buffer (make-octet-buffer)))
    (write-u32 buffer #xfeedfacf)          ; MH_MAGIC_64
    (write-u32 buffer #x0100000c)          ; CPU_TYPE_ARM64
    (write-u32 buffer 0)                   ; CPU_SUBTYPE_ARM64_ALL
    (write-u32 buffer 2)                   ; MH_EXECUTE
    (write-u32 buffer (length commands))
    (write-u32 buffer (reduce #'+ commands :key #'length))
    ;; MH_NOUNDEFS | MH_DYLDLINK | MH_TWOLEVEL | MH_PIE
    (write-u32 buffer #x00200085)
    (write-u32 buffer 0)                   ; reserved
    (dolist (command commands)
      (loop for octet across command
            do (vector-push-extend octet buffer)))
    (dotimes (i (- (layout-text-offset layout) (length buffer)))
      (vector-push-extend 0 buffer))
    (loop for octet across code
          do (vector-push-extend octet buffer))
    (dotimes (i (- (layout-linkedit-offset layout) (length buffer)))
      (vector-push-extend 0 buffer))
    (dotimes (i (layout-linkedit-size layout))
      (vector-push-extend 0 buffer))
    (coerce buffer '(simple-array (unsigned-byte 8) (*)))))
