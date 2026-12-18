(in-package #:wasm-protocol/engine-tests)

;;; Slice 4: the runner over all 90 frozen spec fixtures with the test engine.
;;; The test engine runs almost nothing, so most actions fail; what is checked:
;;; every file reports (none aborts), each kind's total is the number of such
;;; commands, and every assert_malformed and assert_invalid passes (they need
;;; no engine).

(defun command-counts (path)
  "Alist kind -> number of commands of PATH."
  (let ((counts '()))
    (dolist (command (read-wast path) counts)
      (let ((entry (assoc (wast-command-kind command) counts)))
        (if entry
            (incf (cdr entry))
            (setf counts (append counts (list (cons (wast-command-kind command) 1)))))))))

(deftest runner-over-the-spec-suite
  (let ((engine (engine :max-depth 200 :fuel 100000))
        (malformed 0) (malformed-passed 0) (invalid 0) (invalid-passed 0)
        (aborted '()) (miscounted '()))
    (dolist (path (spec-fixture-files))
      (let ((report (value-or-condition (run-wast path engine))))
        (if (not (typep report 'wast-report))
            (push (cons (file-namestring path) (princ-to-string report)) aborted)
            (let ((counts (command-counts path)))
              (unless (equal (mapcar #'car counts) (wast-report-kinds report))
                (push (list (file-namestring path) :kinds) miscounted))
              (loop for (kind . n) in counts
                    unless (eql n (wast-report-total report kind))
                      do (push (list (file-namestring path) kind n (wast-report-total report kind))
                               miscounted))
              (incf malformed (wast-report-total report :assert-malformed))
              (incf malformed-passed (wast-report-passed report :assert-malformed))
              (incf invalid (wast-report-total report :assert-invalid))
              (incf invalid-passed (wast-report-passed report :assert-invalid))))))
    (ok (null aborted) (format nil "no file aborted: ~S" aborted))
    (ok (null miscounted) (format nil "every command counted: ~S" miscounted))
    (ok (= 1300 malformed) (format nil "~D assert_malformed" malformed))
    (ok (= malformed malformed-passed) (format nil "malformed passed ~D of ~D" malformed-passed malformed))
    (ok (= 1477 invalid) (format nil "~D assert_invalid" invalid))
    (ok (= invalid invalid-passed) (format nil "invalid passed ~D of ~D" invalid-passed invalid))))
