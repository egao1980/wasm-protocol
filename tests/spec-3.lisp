(in-package #:wasm-protocol/tests)

;;; WebAssembly 3.0 (wasm-protocol#4), one slice at a time: every file of the
;;; frozen wg-3.0 fixtures (tests/fixtures/spec-3.0/, the files of the slices
;;; shipped so far) through the same checks as the 2.0 suite.

(defparameter *spec-3-file-count* 175
  "Files in tests/fixtures/spec-3.0/ after slice 6 (multi-memory 41, memory64 25,
tail calls 2, typed function references 13, exceptions 6, SIMD 59, relaxed SIMD 7,
GC 22: gc/*.wast 17, type-canon, type-equivalence, type-rec, exceptions/tag, ref_null).")

(defun spec-3-files ()
  "The wg-3.0 fixture files; NIL (and a failing count) while the suite is unknown."
  (ignore-errors (wasm-protocol/conformance:spec-fixture-files :suite :wg-3.0)))

(defun spec-3-name (path)
  "PATH relative to the wg-3.0 fixture directory, e.g. \"memory64/load64.wast\"."
  (enough-namestring path (fixture-path "spec-3.0/")))

(defun reference-3-rows (wast-path)
  "Alist line -> octets (or :REFUSED) of reference-3.0/<path>.txt for WAST-PATH."
  (let* ((name (spec-3-name wast-path))
         (path (fixture-path (format nil "reference-3.0/~A.txt"
                                     (subseq name 0 (- (length name) 5))))))
    (when (probe-file path)
      (with-open-file (s path :external-format :utf-8)
        (loop for line = (read-line s nil)
              while line
              unless (or (zerop (length line)) (char= #\# (char line 0)))
                collect (let* ((space (position #\Space line))
                               (rest (subseq line (1+ space))))
                          (cons (parse-integer line :end space)
                                (if (and (>= (length rest) 7) (string= "refused" rest :end2 7))
                                    :refused
                                    (hex-octets rest)))))))))

(defun report-3 (path failures what)
  (format nil "~A: ~A at lines ~{~A~^, ~}" (spec-3-name path) what
          (mapcar (lambda (f) (if (consp f) (format nil "~A (~A)" (car f) (cdr f)) f))
                  (subseq failures 0 (min 10 (length failures))))))

(defun spec-3-ids ()
  (mapcar #'spec-3-name (spec-3-files)))

(deftest spec-3-fixtures-present
  (let ((files (spec-3-files)))
    (ok (= *spec-3-file-count* (length files))
        (format nil "~D wg-3.0 fixture files" (length files)))
    (ok (equal (spec-3-ids) (sort (copy-list (spec-3-ids)) #'string<))
        "sorted by relative path")
    (ok (member "multi-memory/load0.wast" (spec-3-ids) :test #'string=))
    (ok (member "memory64/table64.wast" (spec-3-ids) :test #'string=))
    (ok (probe-file (fixture-path "spec-3.0/SOURCE")))
    (ok (probe-file (fixture-path "spec-3.0/LICENSE")))))

(deftest-parametrize spec-3-reads
    ((path) :ids (spec-3-ids) :rows (spec-3-files))
  (let ((result (outcome (lambda () (read-wast path)))))
    (ok (eq t result) (format nil "~A reads: ~A" (spec-3-name path) result))))

(deftest-parametrize spec-3-round-trip
    ((path) :ids (spec-3-ids) :rows (spec-3-files))
  (dolist (style '(:folded :flat))
    (let ((failure (first-failure path style)))
      (ok (null failure) (format nil "~A ~(~A~): ~A" (spec-3-name path) style failure)))))

(deftest-parametrize spec-3-malformed-quotes
    ((path) :ids (spec-3-ids) :rows (spec-3-files))
  (let ((missed (handler-case
                    (loop for c in (malformed-quotes path)
                          unless (syntax-error-of (read-wat (wast-command-module-source c)))
                            collect (wast-command-line c))
                  (error (c) (list (format nil "~A" c))))))
    (ok (null missed) (report-3 path missed "assert_malformed not signalled"))))

(deftest-parametrize spec-3-against-reference
    ((path) :ids (spec-3-ids) :rows (spec-3-files))
  (let ((rows (reference-3-rows path))
        (failures '()))
    (handler-case
        (loop for (line . mod) in (text-modules path)
              for reference = (cdr (assoc line rows))
              do (cond ((null reference) (push (cons line "no reference") failures))
                       ((eq reference :refused))
                       (t (let ((result (outcome
                                         (lambda ()
                                           (wasm-equal (read-wasm (write-wasm mod :comments nil))
                                                       (read-wasm reference))))))
                            (unless (eq t result)
                              (push (if (stringp result) (cons line result) line) failures))))))
      (error (e) (push (cons 0 (princ-to-string e)) failures)))
    (ok (null failures) (report-3 path (reverse failures) "differs from the wat crate"))))

(deftest-parametrize spec-3-binary-round-trip
    ((path) :ids (spec-3-ids) :rows (spec-3-files))
  (let ((failures (outcome-octets (lambda () (round-trip-failures path)))))
    (ok (null failures) (format nil "~A: read-wasm . write-wasm: ~A" (spec-3-name path) failures)))
  (let ((failures (outcome-octets (lambda () (round-trip-failures path :names nil :comments nil)))))
    (ok (null failures) (format nil "~A: bare round trip: ~A" (spec-3-name path) failures))))

(deftest-parametrize spec-3-binary-modules
    ((path) :ids (spec-3-ids) :rows (spec-3-files))
  (let ((failures
          (handler-case
              (loop for c in (binary-commands path nil)
                    for result = (outcome (lambda ()
                                            (let ((mod (read-wasm (wast-command-module-source c))))
                                              (wasm-equal mod (read-wasm (write-wasm mod))))))
                    unless (eq t result)
                      collect (if (stringp result) (cons (wast-command-line c) result)
                                  (wast-command-line c)))
            (error (e) (list (princ-to-string e))))))
    (ok (null failures) (report-3 path failures "binary module does not read, or not stably")))
  (let ((failures
          (handler-case
              (loop for c in (binary-commands path t)
                    for octets = (wast-command-module-source c)
                    for condition = (handler-case (progn (read-wasm octets) nil)
                                      (wasm-binary-error (e) e)
                                      (error (e) (princ-to-string e)))
                    unless (and (typep condition 'wasm-binary-error)
                                (integerp (wasm-binary-error-offset condition))
                                (<= 0 (wasm-binary-error-offset condition) (length octets)))
                      collect (if (stringp condition) (cons (wast-command-line c) condition)
                                  (wast-command-line c)))
            (error (e) (list (princ-to-string e))))))
    (ok (null failures) (report-3 path failures "assert_malformed binary not signalled"))))

(deftest-parametrize spec-3-invalid
    ((path) :ids (spec-3-ids) :rows (spec-3-files))
  (let ((failures
          (handler-case
              (loop for c in (invalid-commands path)
                    for result = (refusal c)
                    for expected = (let ((m (wast-command-message c)))
                                     ;; wg-3.0 throw.wast writes "type mismatch: instruction requires â¦": the
                                     ;; detail is the reference interpreter's; compare its head.
                                     (if (starts-with "type mismatch: " m)
                                         "type mismatch"
                                         m))
                    unless (and (validation-error-p result)
                                (starts-with expected (wasm-validation-error-message result)))
                      collect (cons (wast-command-line c)
                                    (format nil "expected ~S, got ~S" expected
                                            (if (validation-error-p result)
                                                (wasm-validation-error-message result)
                                                result))))
            (error (e) (list (princ-to-string e))))))
    (ok (null failures) (report-3 path failures "assert_invalid not refused with the spec's message"))))

(deftest-parametrize spec-3-valid
    ((path) :ids (spec-3-ids) :rows (spec-3-files))
  (let ((failures (outcome-octets (lambda () (valid-failures path #'identity)))))
    (ok (null failures) (report-3 path (if (listp failures) failures (list failures))
                                  "valid module refused")))
  (let ((failures (outcome-octets
                   (lambda () (valid-failures path (lambda (m) (read-wasm (write-wasm m))))))))
    (ok (null failures) (report-3 path (if (listp failures) failures (list failures))
                                  "valid module refused after write-wasm / read-wasm"))))
