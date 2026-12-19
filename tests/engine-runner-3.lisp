(in-package #:wasm-protocol/engine-tests)

;;; WebAssembly 3.0 slice 1 (wasm-protocol#30): the conformance system's suites,
;;; superseded 2.0 commands, 3.0 script commands and the spectest table64.

(defun fixture-2 (name)
  (merge-pathnames name (spec-fixture-directory)))

(deftest spec-suites
  (ok (equal (spec-fixture-files) (spec-fixture-files :suite :wg-2.0)) ":wg-2.0 is the default")
  (ok (= 90 (length (spec-fixture-files :suite :wg-2.0))))
  (let ((files (spec-fixture-files :suite :wg-3.0))
        (directory (spec-fixture-directory :suite :wg-3.0)))
    (ok (= 258 (length files)))
    (ok (every (lambda (f) (equal "wast" (pathname-type f))) files))
    (ok (equal "address.wast" (enough-namestring (first files) directory))
        "sorted by path relative to the suite directory")
    (ok (equal "utf8-invalid-encoding.wast" (enough-namestring (car (last files)) directory)))
    (ok (probe-file (merge-pathnames "SOURCE" directory)))))

(deftest superseded-commands
  (ok (equal '(10 11 79 83 87) (mapcar #'car (spec-superseded-commands (fixture-2 "memory.wast")))))
  (ok (every (lambda (entry) (stringp (cdr entry)))
             (spec-superseded-commands (fixture-2 "memory.wast"))))
  (ok (equal '(487 491 495) (mapcar #'car (spec-superseded-commands (fixture-2 "imports.wast")))))
  (ok (equal '(125 145 165 184 203 223 242 261 279 297)
             (mapcar #'car (spec-superseded-commands (fixture-2 "binary.wast")))))
  (ok (equal '(217 225 525 533 541 550) (mapcar #'car (spec-superseded-commands (fixture-2 "binary-leb128.wast")))))
  (ok (equal '(27 31 35) (mapcar #'car (spec-superseded-commands (fixture-2 "table.wast")))))
  (ok (equal '(213) (mapcar #'car (spec-superseded-commands (fixture-2 "address.wast")))))
  (ok (equal '(891 910 929 948 967) (mapcar #'car (spec-superseded-commands (fixture-2 "align.wast")))))
  (ok (null (spec-superseded-commands (fixture-2 "i32.wast"))))
  (ok (= 41 (loop for f in (spec-fixture-files) sum (length (spec-superseded-commands f)))))
  (ok (null (spec-superseded-commands (first (spec-fixture-files :suite :wg-3.0))))
      "3.0 files supersede nothing"))

(deftest runner-skips-superseded
  (let ((report (run-wast (fixture-2 "memory.wast") (engine))))
    (ok (equal '(10 11 79 83 87) (mapcar #'first (wast-report-skipped report))))
    (ok (equal '(:assert-invalid :assert-invalid :assert-malformed :assert-malformed :assert-malformed) (mapcar #'second (wast-report-skipped report))))
    (ok (every #'stringp (mapcar #'third (wast-report-skipped report))))
    (ok (= (wast-report-passed report :assert-invalid) (wast-report-total report :assert-invalid))
        "what is left of assert_invalid passes"))
  (ok (null (wast-report-skipped (run-wast "(module)" (engine)))) "script text skips nothing"))

(deftest runner-names-3-files
  (let ((file (find "memory64/address64.wast" (spec-fixture-files :suite :wg-3.0)
                    :key (lambda (f) (enough-namestring f (spec-fixture-directory :suite :wg-3.0)))
                    :test #'equal)))
    (ok (equal "memory64/address64.wast" (wast-report-name (run-wast file (engine))))))
  (ok (equal "i32.wast" (wast-report-name (run-wast (fixture-2 "i32.wast") (engine))))))

(deftest runner-module-definition-and-instance
  (let ((report (run-wast (w "(module definition $M (memory 1))
(module instance $I $M)
(module instance)
(register `r` $I)
(module definition $N (memory 1) (memory 2))") (engine))))
    (ok (equal '(:module-definition :module-instance :register) (wast-report-kinds report)))
    (ok (= 2 (wast-report-passed report :module-definition)))
    (ok (= 2 (wast-report-passed report :module-instance)))
    (ok (= 1 (wast-report-passed report :register)) "the instance is named $I")
    (ok (null (wast-report-failures report))))
  (let ((report (run-wast (w "(module definition $M (memory 1) (memory 1) (func (drop (i32.load 2 (i32.const 0)))))") (engine))))
    (ok (= 0 (wast-report-passed report :module-definition)) "an invalid definition fails")))

(deftest spectest-table64
  (let* ((spectest (make-spectest (engine)))
         (table (instance-export spectest "table64")))
    (ok (typep table 'table-extern))
    (ok (= 10 (table-size table)))
    (ok (= 10 (table-size (instance-export spectest "table"))) "table stays")))
