(in-package #:wasm-protocol/tests)

;;; Slice 3: the spec suite fixtures (WebAssembly/spec wg-2.0, no SIMD) through
;;; validate-module. Every assert_invalid module is refused; every other module
;;; (module, assert_trap, assert_unlinkable, assert_uninstantiable) is valid.

(defparameter *invalid-skips* '()
  "(file line reason) of assert_invalid cases that need a feature outside 2.0
without SIMD. The wg-2.0 fixtures need none; the list stays for #4.")

(defun skipped-invalid-p (path line)
  (find-if (lambda (skip)
             (and (string= (first skip) (fixture-name path)) (= (second skip) line)))
           *invalid-skips*))

(defun command-module (command)
  "The module of COMMAND: the parsed text module, a quote module read with
read-wat, a binary module read with read-wasm."
  (ecase (wast-command-module-form command)
    (:text (wast-command-module command))
    (:quote (read-wat (wast-command-module-source command)))
    (:binary (read-wasm (wast-command-module-source command)))))

(defun superseded-p (path line)
  "True when the 2.0 command of PATH at LINE is one WebAssembly 3.0 changed."
  (assoc line (wasm-protocol/conformance:spec-superseded-commands path)))

(defun invalid-commands (path)
  (loop for c in (read-wast path)
        when (and (eq :assert-invalid (wast-command-kind c))
                  (wast-command-module-form c)
                  (not (skipped-invalid-p path (wast-command-line c)))
                  (not (superseded-p path (wast-command-line c))))
          collect c))

(defun valid-commands (path)
  (loop for c in (read-wast path)
        when (and (wast-command-module-form c)
                  (member (wast-command-kind c)
                          '(:module :module-definition :assert-trap :assert-unlinkable
                            :assert-uninstantiable)))
          collect c))

(defun refusal (command)
  "What validating COMMAND's module signals: the WASM-VALIDATION-ERROR, the text
of any other error, or NIL when it validates."
  (handler-case (progn (validate-module (command-module command)) nil)
    (error (e) (if (validation-error-p e) e (princ-to-string e)))))

(deftest spec-suite-invalid-refused
  (let ((total 0) (refused 0))
    (dolist (path (fixture-files))
      (let ((failures
              (loop for c in (invalid-commands path)
                    for result = (refusal c)
                    do (incf total)
                    if (validation-error-p result)
                      do (incf refused)
                    else
                      collect (if (stringp result)
                                  (cons (wast-command-line c) result)
                                  (wast-command-line c)))))
        (ok (null failures) (report path failures "assert_invalid not refused"))))
    (ok (= 1464 total)
        (format nil "~D assert_invalid modules, ~D skipped, 13 superseded by 3.0" total
                (length *invalid-skips*)))
    (ok (= refused total) (format nil "invalid refused ~D of ~D" refused total))))

(deftest spec-suite-invalid-messages
  (let ((total 0) (matched 0))
    (dolist (path (fixture-files))
      (let ((failures
              (loop for c in (invalid-commands path)
                    for result = (refusal c)
                    for expected = (wast-command-message c)
                    do (incf total)
                    if (and (validation-error-p result)
                            (starts-with expected (wasm-validation-error-message result)))
                      do (incf matched)
                    else
                      collect (cons (wast-command-line c)
                                    (format nil "expected ~S, got ~S" expected
                                            (if (validation-error-p result)
                                                (wasm-validation-error-message result)
                                                result))))))
        (ok (null failures) (report path failures "message differs from the spec"))))
    (ok (= matched total) (format nil "invalid messages matched ~D of ~D" matched total))))

(defun valid-failures (path transform)
  "(line . text) or line of each valid module of PATH that, after TRANSFORM,
does not validate."
  (loop for c in (valid-commands path)
        for result = (outcome (lambda ()
                                (validate-module (funcall transform (command-module c)))
                                t))
        unless (eq t result)
          collect (if (stringp result) (cons (wast-command-line c) result) (wast-command-line c))))

(defun check-valid-modules (transform what)
  (let ((total 0) (failed 0))
    (dolist (path (fixture-files))
      (let ((failures (valid-failures path transform)))
        (incf total (length (valid-commands path)))
        (incf failed (length failures))
        (ok (null failures) (report path failures what))))
    (ok (= 1243 total) (format nil "~D valid modules" total))
    (ok (zerop failed) (format nil "valid passed ~D of ~D" (- total failed) total))))

(deftest spec-suite-valid-modules
  (check-valid-modules #'identity "valid module refused"))

(deftest spec-suite-valid-modules-binary-round-trip
  (check-valid-modules (lambda (module) (read-wasm (write-wasm module)))
                       "valid module refused after write-wasm / read-wasm"))
