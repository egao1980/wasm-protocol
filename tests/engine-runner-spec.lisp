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

(defun counts-without-skipped (counts report)
  "COUNTS less the commands REPORT skipped, kinds left with none dropped."
  (loop for (kind . n) in counts
        for left = (- n (count kind (wast-report-skipped report) :key #'second))
        when (plusp left)
          collect (cons kind left)))

(defun check-runner-over (files &key malformed-count invalid-count skipped-count)
  (let ((engine (engine :max-depth 200 :fuel 100000))
        (malformed 0) (malformed-passed 0) (invalid 0) (invalid-passed 0) (skipped 0)
        (aborted '()) (miscounted '()) (unlisted '()))
    (dolist (path files)
      (let ((report (value-or-condition (run-wast path engine))))
        (if (not (typep report 'wast-report))
            (push (cons (file-namestring path) (princ-to-string report)) aborted)
            (let ((counts (counts-without-skipped (command-counts path) report))
                  (superseded (spec-superseded-commands path)))
              (unless (equal (mapcar #'car counts) (wast-report-kinds report))
                (push (list (file-namestring path) :kinds) miscounted))
              (loop for (kind . n) in counts
                    unless (eql n (wast-report-total report kind))
                      do (push (list (file-namestring path) kind n (wast-report-total report kind))
                               miscounted))
              (dolist (entry (wast-report-skipped report))
                (incf skipped)
                (unless (and (assoc (first entry) superseded) (stringp (third entry)))
                  (push (cons (file-namestring path) entry) unlisted)))
              (unless (= (length superseded) (length (wast-report-skipped report)))
                (push (list (file-namestring path) :skipped (length superseded)
                            (length (wast-report-skipped report)))
                      miscounted))
              (incf malformed (wast-report-total report :assert-malformed))
              (incf malformed-passed (wast-report-passed report :assert-malformed))
              (incf invalid (wast-report-total report :assert-invalid))
              (incf invalid-passed (wast-report-passed report :assert-invalid))))))
    (ok (null aborted) (format nil "no file aborted: ~S" aborted))
    (ok (null miscounted) (format nil "every command counted: ~S" miscounted))
    (ok (null unlisted) (format nil "every skipped command is superseded: ~S" unlisted))
    (ok (= skipped-count skipped) (format nil "~D commands skipped" skipped))
    (when malformed-count
      (ok (= malformed-count malformed) (format nil "~D assert_malformed" malformed)))
    (ok (= malformed malformed-passed) (format nil "malformed passed ~D of ~D" malformed-passed malformed))
    (when invalid-count
      (ok (= invalid-count invalid) (format nil "~D assert_invalid" invalid)))
    (ok (= invalid invalid-passed) (format nil "invalid passed ~D of ~D" invalid-passed invalid))))

(deftest runner-over-the-spec-suite
  ;; 26 commands of wg-2.0 are superseded by WebAssembly 3.0 (slices 1, 3 and 5).
  (check-runner-over (spec-fixture-files) :malformed-count 1279 :invalid-count 1472
                                          :skipped-count 26))

(deftest runner-over-the-spec-3-suite
  (let ((files (ignore-errors (spec-fixture-files :suite :wg-3.0))))
    (ok (= 153 (length files)) (format nil "~D wg-3.0 files" (length files)))
    (check-runner-over files :skipped-count 0)))
