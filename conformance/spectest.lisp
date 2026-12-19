(in-package #:wasm-protocol/conformance)

;;; Slice 4: the spectest host module and the frozen spec fixtures.
;;; Contract stub: to implement.

(defparameter *spectest-prints*
  '(("print") ("print_i32" "i32") ("print_i64" "i64") ("print_f32" "f32")
    ("print_f64" "f64") ("print_i32_f32" "i32" "f32") ("print_f64_f64" "f64" "f64"))
  "(name param...) of the spectest print functions.")

(defun spectest-wat ()
  (with-output-to-string (s)
    (format s "(module~%")
    (dolist (row *spectest-prints*)
      (format s "  (import \"spectest-host\" ~S (func $~A~@[ (param~{ ~A~})~]))~%"
              (first row) (first row) (rest row)))
    (dolist (row *spectest-prints*)
      (format s "  (export ~S (func $~A))~%" (first row) (first row)))
    (format s "  (global (export \"global_i32\") i32 (i32.const 666))~%")
    (format s "  (global (export \"global_i64\") i64 (i64.const 666))~%")
    (format s "  (global (export \"global_f32\") f32 (f32.const 666.6))~%")
    (format s "  (global (export \"global_f64\") f64 (f64.const 666.6))~%")
    (format s "  (table (export \"table\") 10 20 funcref)~%")
    (format s "  (table (export \"table64\") i64 10 20 funcref)~%")
    (format s "  (memory (export \"memory\") 1 2))~%")))

(defvar *spectest-module* nil
  "The spectest module, read once (a module is read-only data).")

(defun spectest-module ()
  (or *spectest-module*
      (setf *spectest-module* (read-wat (spectest-wat)))))

(defun print-text (value)
  (if (wasm-float-p value)
      (let ((number (wasm-float-number value)))
        (if (keywordp number) (string-downcase (symbol-name number)) (princ-to-string number)))
      (princ-to-string value)))

(defun spectest-print-function (name params output)
  (make-host-function
   (list (mapcar (lambda (p) (intern (string-upcase p) :keyword)) params) '())
   (lambda (&rest args)
     (when output
       (format output "~A~{ ~A~}~%" name (mapcar #'print-text args)))
     (values))
   :name name))

(defun make-spectest (engine &key output)
  "The spectest module of the reference interpreter, instantiated on ENGINE. Its
print functions write one line each to OUTPUT when OUTPUT is non-NIL."
  (instantiate engine (spectest-module)
               :imports (list (cons "spectest-host"
                                    (mapcar (lambda (row)
                                              (cons (first row)
                                                    (spectest-print-function
                                                     (first row) (rest row) output)))
                                            *spectest-prints*)))))

(defparameter *spec-suites*
  '((:wg-2.0 "tests/fixtures/spec/" nil)
    (:wg-3.0 "tests/fixtures/spec-3.0/" t))
  "Suite -> its directory under wasm-protocol and whether its files are in
subdirectories.")

(defun suite-row (suite)
  (or (assoc suite *spec-suites*)
      (error 'type-error :datum suite
                         :expected-type `(member ,@(mapcar #'first *spec-suites*)))))

(defun spec-fixture-directory (&key (suite :wg-2.0))
  "The directory of the frozen spec SUITE shipped with wasm-protocol: :wg-2.0
(WebAssembly 2.0) or :wg-3.0 (WebAssembly 3.0, the whole core suite)."
  (let ((dir (asdf:system-relative-pathname "wasm-protocol"
                                            (second (suite-row suite)))))
    (or (probe-file dir) dir)))

(defun spec-fixture-files (&key (suite :wg-2.0))
  "The .wast files of the spec SUITE, sorted by path relative to its directory
(:wg-3.0 takes subdirectories too)."
  (let ((root (spec-fixture-directory :suite suite)))
    (sort (directory (merge-pathnames
                      (make-pathname :directory (and (third (suite-row suite))
                                                     '(:relative :wild-inferiors))
                                     :name :wild :type "wast")
                      root))
          #'string< :key (lambda (path) (enough-namestring path root)))))

(defparameter *superseded-commands*
  '(("align.wast"
     (891 . "alignment bits up to 63 are well-formed in WebAssembly 3.0 (invalid instead)")
     (910 . "alignment bits up to 63 are well-formed in WebAssembly 3.0 (invalid instead)")
     (929 . "alignment bits up to 63 are well-formed in WebAssembly 3.0 (invalid instead)")
     (948 . "memarg bit 6 means a memory index follows in WebAssembly 3.0")
     (967 . "memarg bit 6 means a memory index follows in WebAssembly 3.0"))
    ("memory.wast"
     (10 . "multiple memories are valid in WebAssembly 3.0")
     (11 . "multiple memories are valid in WebAssembly 3.0")
     (79 . "text limits are u64 in WebAssembly 3.0 (invalid: memory size)")
     (83 . "text limits are u64 in WebAssembly 3.0 (invalid: memory size)")
     (87 . "text limits are u64 in WebAssembly 3.0 (invalid: memory size)"))
    ("imports.wast"
     (487 . "multiple memories are valid in WebAssembly 3.0")
     (491 . "multiple memories are valid in WebAssembly 3.0")
     (495 . "multiple memories are valid in WebAssembly 3.0"))
    ("binary.wast"
     (125 . "the reserved byte is a memory index in WebAssembly 3.0 (unknown memory: invalid)")
     (145 . "the zero byte expected is a memory index in WebAssembly 3.0")
     (165 . "the zero byte expected is a memory index in WebAssembly 3.0")
     (184 . "the zero byte expected is a memory index in WebAssembly 3.0")
     (203 . "the zero byte expected is a memory index in WebAssembly 3.0")
     (223 . "the reserved byte is a memory index in WebAssembly 3.0 (unknown memory: invalid)")
     (242 . "the zero byte expected is a memory index in WebAssembly 3.0")
     (261 . "the zero byte expected is a memory index in WebAssembly 3.0")
     (279 . "the zero byte expected is a memory index in WebAssembly 3.0")
     (297 . "the zero byte expected is a memory index in WebAssembly 3.0"))
    ("binary-leb128.wast"
     (217 . "limits are u64 for 64-bit memories in WebAssembly 3.0")
     (225 . "limits are u64 for 64-bit memories in WebAssembly 3.0")
     (525 . "limits are u64 for every memory in WebAssembly 3.0 (invalid: memory size)")
     (533 . "limits are u64 for every memory in WebAssembly 3.0 (invalid: memory size)")
     (541 . "limits are u64 for every memory in WebAssembly 3.0 (invalid: memory size)")
     (550 . "limits are u64 for every memory in WebAssembly 3.0 (invalid: memory size)"))
    ("table.wast"
     (27 . "a table size past 2^32-1 reads in WebAssembly 3.0 (invalid: table size)")
     (31 . "a table size past 2^32-1 reads in WebAssembly 3.0 (invalid: table size)")
     (35 . "a table size past 2^32-1 reads in WebAssembly 3.0 (invalid: table size)"))
    ("address.wast"
     (213 . "a memarg offset past 2^32-1 reads in WebAssembly 3.0 (invalid: offset out of range)"))
    ("data.wast"
     (88 . "extended constants: a data offset reads any immutable global in WebAssembly 3.0")
     (92 . "extended constants: a data offset reads any immutable global in WebAssembly 3.0"))
    ("elem.wast"
     (170 . "extended constants: an element offset reads any immutable global in WebAssembly 3.0")
     (174 . "extended constants: an element offset reads any immutable global in WebAssembly 3.0"))
    ("global.wast"
     (272 . "the message is \"immutable global\" in WebAssembly 3.0")
     (277 . "the message is \"immutable global\" in WebAssembly 3.0")
     (351 . "extended constants: a global's init reads the globals before it in WebAssembly 3.0")
     (355 . "extended constants: a global's init reads the globals before it in WebAssembly 3.0")))
  "wg-2.0 file name -> ((line . reason) ...), in script order: the commands whose
expectation WebAssembly 3.0 changed (now valid, well-formed, or refused with
another message).")

(defun spec-superseded-commands (path)
  "((line . reason) ...) of the commands of the wg-2.0 fixture file PATH that
WebAssembly 3.0 changed, in script order; NIL for any other file."
  (let ((file (ignore-errors (probe-file path))))
    (and file
         (equal (pathname-directory file)
                (pathname-directory (spec-fixture-directory :suite :wg-2.0)))
         (copy-alist (rest (assoc (file-namestring file) *superseded-commands*
                                  :test #'string=))))))

(defun fixture-name (path)
  "The report name of fixture file PATH: its path relative to the wg-3.0
directory for a file under it, else its file name."
  (let* ((file (ignore-errors (probe-file path)))
         (root (spec-fixture-directory :suite :wg-3.0))
         (top (pathname-directory root))
         (dir (and file (pathname-directory file))))
    (if (and dir (>= (length dir) (length top))
             (equal top (subseq dir 0 (length top))))
        (enough-namestring file root)
        (file-namestring path))))
