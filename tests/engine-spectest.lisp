(in-package #:wasm-protocol/engine-tests)

;;; Slice 4: the spectest host module and the frozen spec fixtures.

(deftest spectest-exports
  (let ((spectest (make-spectest (engine))))
    (ok (typep spectest 'wasm-instance))
    (ok (equal '("global_f32" "global_f64" "global_i32" "global_i64"
                 "memory" "print" "print_f32" "print_f64" "print_f64_f64"
                 "print_i32" "print_i32_f32" "print_i64" "table" "table64")
               (sort (mapcar #'car (instance-exports spectest)) #'string<)))))

(deftest spectest-functions
  (let ((spectest (make-spectest (engine))))
    (dolist (row '(("print" ())
                   ("print_i32" (:i32))
                   ("print_i64" (:i64))
                   ("print_f32" (:f32))
                   ("print_f64" (:f64))
                   ("print_i32_f32" (:i32 :f32))
                   ("print_f64_f64" (:f64 :f64))))
      (let ((extern (instance-export spectest (first row))))
        (ok (and extern (eq :func (extern-kind extern))
                 (equal (list (second row) '()) (type-signature (extern-type extern))))
            (first row))))))

(deftest spectest-globals-table-memory
  (let ((spectest (make-spectest (engine))))
    (flet ((global (name) (instance-export spectest name)))
      (ok (eql 666 (global-value (global "global_i32"))))
      (ok (eql 666 (global-value (global "global_i64"))))
      (ok (equalp (f32 #x4426A666) (global-value (global "global_f32"))))
      (ok (equalp (f64 #x4084D4CCCCCCCCCD) (global-value (global "global_f64"))))
      (dolist (name '("global_i32" "global_i64" "global_f32" "global_f64"))
        (ng (global-mutable (extern-type (global name))) (format nil "~A immutable" name)))
      (ok (equal '(:i32 :i64 :f32 :f64)
                 (mapcar (lambda (name) (val-type-key (global-val-type (extern-type (global name)))))
                         '("global_i32" "global_i64" "global_f32" "global_f64")))))
    (let ((table (instance-export spectest "table")))
      (ok (equal '(10 20) (limits-of (extern-type table))))
      (ok (eq :funcref (val-type-key (table-ref-type (extern-type table))))))
    (ok (equal '(1 2) (limits-of (extern-type (instance-export spectest "memory")))))))

(deftest spectest-print-output
  (let* ((output (make-string-output-stream))
         (spectest (make-spectest (engine) :output output)))
    (ok (equal '() (invoke spectest "print_i32" '(7))))
    (invoke spectest "print" '())
    (let ((lines (with-input-from-string (s (get-output-stream-string output))
                   (loop for line = (read-line s nil) while line collect line))))
      (ok (= 2 (length lines)) "one line per call")
      (ok (starts-with "print_i32" (first lines)))
      (ok (starts-with "print" (second lines)))))
  (ok (equal '() (invoke (make-spectest (engine)) "print_f64" '(1))) "no OUTPUT: discarded"))

(deftest spec-fixtures-are-public
  (let ((directory (spec-fixture-directory))
        (files (spec-fixture-files)))
    (ok (pathnamep directory))
    (ok (probe-file (merge-pathnames "SOURCE" directory)) "the frozen suite's SOURCE")
    (ok (= 90 (length files)))
    (ok (every (lambda (path) (equal "wast" (pathname-type path))) files))
    (ok (equal (mapcar #'namestring files)
               (sort (mapcar #'namestring files) #'string<))
        "sorted by name")
    (ok (find "i32" files :key #'pathname-name :test #'string=))))
