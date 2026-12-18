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

(defun spec-fixture-directory ()
  "The frozen WebAssembly 2.0 spec suite shipped with wasm-protocol."
  (asdf:system-relative-pathname "wasm-protocol" "tests/fixtures/spec/"))

(defun spec-fixture-files ()
  "The .wast files of the spec suite, sorted by name."
  (sort (directory (merge-pathnames (make-pathname :name :wild :type "wast")
                                    (spec-fixture-directory)))
        #'string< :key #'namestring))
