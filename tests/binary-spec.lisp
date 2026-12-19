(in-package #:wasm-protocol/tests)

;;; The spec suite fixtures (WebAssembly/spec wg-2.0) through the binary format:
;;; against the wat crate's references, round trips, binary modules.

(defun text-modules (path)
  "(line . module) for every text module of PATH and every quote module outside
assert_malformed, LINE as read-wast reports it."
  (loop for c in (read-wast path)
        for form = (wast-command-module-form c)
        when (eq form :text)
          collect (cons (wast-command-line c) (wast-command-module c))
        when (and (eq form :quote) (not (eq :assert-malformed (wast-command-kind c))))
          collect (cons (wast-command-line c) (read-wat (wast-command-module-source c)))))

(defun binary-commands (path malformed)
  "The (module binary ...) commands of PATH under assert_malformed (MALFORMED true)
or not, without the 2.0 commands WebAssembly 3.0 changed."
  (loop for c in (read-wast path)
        when (and (eq :binary (wast-command-module-form c))
                  (eq (and malformed t) (eq :assert-malformed (wast-command-kind c)))
                  (not (assoc (wast-command-line c)
                              (wasm-protocol/conformance:spec-superseded-commands path))))
          collect c))

(defun report (path failures what)
  (format nil "~A: ~A at lines ~{~A~^, ~}" (fixture-name path) what
          (mapcar (lambda (f) (if (consp f) (format nil "~A (~A)" (car f) (cdr f)) f))
                  (subseq failures 0 (min 10 (length failures))))))

(deftest spec-references-present
  (let ((rows (loop for path in (fixture-files) append (reference-rows path))))
    (ok (= 2657 (length rows)) "one reference per text and quote module")
    (ok (= 1 (count :refused rows :key #'cdr)) "the wat crate refuses one")))

(deftest spec-suite-against-reference
  (let ((compared 0))
    (dolist (path (fixture-files))
      (let ((rows (reference-rows path))
            (failures '()))
        (loop for (line . mod) in (text-modules path)
              for reference = (cdr (assoc line rows))
              do (cond ((null reference) (push (cons line "no reference") failures))
                       ((eq reference :refused))
                       (t (incf compared)
                          (let ((result (outcome
                                         (lambda ()
                                           (wasm-equal (read-wasm (write-wasm mod :comments nil))
                                                       (read-wasm reference))))))
                            (unless (eq t result)
                              (push (if (stringp result) (cons line result) line) failures))))))
        (ok (null failures) (report path (reverse failures) "differs from the wat crate"))))
    (ok (= 2656 compared) (format nil "~D modules compared" compared))))

(defun round-trip-failures (path &rest keys)
  (loop for (line . mod) in (text-modules path)
        for result = (outcome (lambda ()
                                (wasm-equal (apply #'read-wasm (apply #'write-wasm mod keys) keys)
                                            (apply #'module-binary-form mod keys))))
        unless (eq t result)
          collect (if (stringp result) (cons line result) line)))

(deftest spec-suite-binary-round-trip
  (dolist (path (fixture-files))
    (let ((failures (round-trip-failures path)))
      (ok (null failures) (report path failures "read-wasm . write-wasm /= module-binary-form")))))

(deftest spec-suite-binary-round-trip-bare
  (dolist (path (fixture-files))
    (let ((failures (round-trip-failures path :names nil :comments nil)))
      (ok (null failures) (report path failures "round trip with :names nil :comments nil")))))

(deftest spec-suite-binary-modules-read
  (let ((total 0))
    (dolist (path (fixture-files))
      (let ((failures
              (loop for c in (binary-commands path nil)
                    for octets = (wast-command-module-source c)
                    for result = (outcome (lambda ()
                                            (let ((mod (read-wasm octets)))
                                              (wasm-equal mod (read-wasm (write-wasm mod))))))
                    do (incf total)
                    unless (eq t result)
                      collect (if (stringp result)
                                  (cons (wast-command-line c) result)
                                  (wast-command-line c)))))
        (ok (null failures) (report path failures "binary module does not read, or not stably"))))
    (ok (= 63 total) (format nil "~D binary modules" total))))

(deftest spec-suite-binary-malformed
  (let ((total 0))
    (dolist (path (fixture-files))
      (let ((failures
              (loop for c in (binary-commands path t)
                    for octets = (wast-command-module-source c)
                    for condition = (handler-case (progn (read-wasm octets) nil)
                                      (wasm-binary-error (e) e)
                                      (error (e) (princ-to-string e)))
                    do (incf total)
                    unless (and (typep condition 'wasm-binary-error)
                                (integerp (wasm-binary-error-offset condition))
                                (<= 0 (wasm-binary-error-offset condition) (length octets)))
                      collect (if (stringp condition)
                                  (cons (wast-command-line c) condition)
                                  (wast-command-line c)))))
        (ok (null failures) (report path failures "assert_malformed binary not signalled"))))
    (ok (= 702 total) (format nil "~D malformed binary modules (17 superseded by 3.0)" total))))
