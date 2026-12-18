(in-package #:wasm-protocol/conformance)

;;; Slice 4: running .wast scripts against an engine; reports.
;;; Contract stub: to implement.

(defclass wast-report ()
  ((name :initarg :name :reader wast-report-name)
   (counts :initform '() :accessor report-counts
           :documentation "((kind passed . total) ...), kinds in order of first appearance.")
   (failures :initform '() :accessor report-failures-reversed))
  (:documentation "The outcome of one .wast script."))

(defclass wast-failure ()
  ((line :initarg :line :reader wast-failure-line)
   (kind :initarg :kind :reader wast-failure-kind)
   (reason :initarg :reason :reader wast-failure-reason))
  (:documentation "A command that failed: its LINE, KIND and REASON (a string)."))

(defun wast-report-kinds (report)
  "The command kinds of REPORT, in order of first appearance."
  (mapcar #'first (report-counts report)))

(defun wast-report-passed (report kind)
  (or (cadr (assoc kind (report-counts report))) 0))

(defun wast-report-total (report kind)
  (or (cddr (assoc kind (report-counts report))) 0))

(defun wast-report-failures (report)
  "The failures of REPORT, in script order."
  (reverse (report-failures-reversed report)))

(defun record-command (report kind line passed reason)
  (let ((entry (assoc kind (report-counts report))))
    (unless entry
      (setf entry (list* kind 0 0))
      (setf (report-counts report) (append (report-counts report) (list entry))))
    (incf (cddr entry))
    (if passed
        (incf (cadr entry))
        (push (make-instance 'wast-failure :line line :kind kind :reason reason)
              (report-failures-reversed report)))))

(defun kind-word (kind)
  (substitute #\_ #\- (string-downcase (symbol-name kind))))

(defun wast-report-summary (report)
  "\"<name>: <kind> <passed>/<total>, ...\""
  (format nil "~A: ~{~A~^, ~}" (wast-report-name report)
          (mapcar (lambda (entry)
                    (format nil "~A ~D/~D" (kind-word (first entry)) (cadr entry) (cddr entry)))
                  (report-counts report))))

(defun reason-text (condition)
  "CONDITION's text, never empty; a broken report does not escape."
  (let ((text (ignore-errors (princ-to-string condition))))
    (if (and text (plusp (length text)))
        text
        (format nil "~(~A~)" (type-of condition)))))

(defun prefixp (prefix string)
  (and (stringp prefix) (stringp string)
       (<= (length prefix) (length string))
       (string= prefix string :end2 (length prefix))))

;;; Per-file state

(defstruct (wast-run (:constructor make-wast-run (engine registry spectest)))
  engine
  registry
  spectest
  (current nil)
  (named '())
  (registered '()))

(defun run-imports (run)
  (append (wast-run-registered run)
          (and (wast-run-spectest run) (list (cons "spectest" (wast-run-spectest run))))
          (wast-run-registry run)))

(defun command-module (command)
  (ecase (wast-command-module-form command)
    (:text (wast-command-module command))
    (:quote (read-wat (wast-command-module-source command)))
    (:binary (read-wasm (wast-command-module-source command)))))

(defun target-instance (run name)
  (or (if name
          (cdr (assoc name (wast-run-named run) :test #'string=))
          (wast-run-current run))
      (if name
          (error "unknown module $~A" name)
          (error "no module"))))

(defun argument-value (insn)
  (let ((arg (first (instruction-args insn))))
    (case (instruction-op insn)
      ((:i32.const :i64.const) arg)
      (:f32.const (make-wasm-float :f32 arg))
      (:f64.const (make-wasm-float :f64 arg))
      (:ref.null :null)
      (:ref.extern arg)
      (t (error "unsupported argument ~(~A~)" (instruction-op insn))))))

(defun perform-action (run action)
  "Values of ACTION, a list."
  (let ((instance (target-instance run (wast-action-module action)))
        (name (wast-action-name action)))
    (ecase (wast-action-kind action)
      (:invoke (invoke instance name (mapcar #'argument-value (wast-action-args action))))
      (:get (let ((extern (instance-export instance name)))
              (unless (typep extern 'global-extern)
                (error "no global ~S" name))
              (list (global-value extern)))))))

(defun expected-value-p (insn value)
  (let ((arg (first (instruction-args insn))))
    (flet ((float-matches (kind)
             (and (wasm-float-p value)
                  (eq kind (wasm-float-kind value))
                  (case arg
                    (:nan-canonical (wasm-float-canonical-nan-p value))
                    (:nan-arithmetic (wasm-float-arithmetic-nan-p value))
                    (t (eql arg (wasm-float-bits value)))))))
      (case (instruction-op insn)
        (:i32.const (and (integerp value) (= (wasm-signed arg 32) (wasm-signed value 32))))
        (:i64.const (and (integerp value) (= (wasm-signed arg 64) (wasm-signed value 64))))
        (:f32.const (float-matches :f32))
        (:f64.const (float-matches :f64))
        (:ref.null (eq value :null))
        (:ref.extern (eql value arg))
        (:ref.func (typep value 'function-extern))
        (t nil)))))

(defun signalled (thunk)
  "The serious condition THUNK signals, or NIL when it returns."
  (handler-case (progn (funcall thunk) nil)
    (serious-condition (c) c)))

(defun expect-condition (condition type reader text)
  "Values: passed-p and a reason."
  (cond ((null condition)
         (values nil (format nil "expected ~(~A~) ~S, got none" type text)))
        ((and (typep condition type) (prefixp text (funcall reader condition)))
         t)
        (t (values nil (reason-text condition)))))

(defun run-command (run command)
  "Run COMMAND. Values: passed-p and a reason when it fails."
  (let ((engine (wast-run-engine run))
        (message (wast-command-message command)))
    (flet ((instantiate-module ()
             (instantiate engine (command-module command) :imports (run-imports run)))
           (action ()
             (perform-action run (wast-command-action command))))
      (ecase (wast-command-kind command)
        (:module
         (setf (wast-run-current run) nil)
         (let ((instance (instantiate-module))
               (id (wast-command-module-name command)))
           (setf (wast-run-current run) instance)
           (when id (push (cons id instance) (wast-run-named run)))
           t))
        (:register
         (push (cons (wast-command-name command)
                     (target-instance run (wast-command-module-name command)))
               (wast-run-registered run))
         t)
        ((:invoke :get)
         (action)
         t)
        (:assert-return
         (let ((results (action))
               (expected (wast-command-expected command)))
           (if (and (= (length results) (length expected))
                    (every #'expected-value-p expected results))
               t
               (values nil (format nil "expected~{ ~A~}, got ~S"
                                   (mapcar (lambda (insn)
                                             (format nil "~(~A~) ~S" (instruction-op insn)
                                                     (instruction-args insn)))
                                           expected)
                                   results)))))
        (:assert-trap
         (expect-condition (signalled (if (wast-command-action command)
                                          #'action
                                          #'instantiate-module))
                           'wasm-trap #'wasm-trap-message message))
        (:assert-exhaustion
         (expect-condition (signalled #'action)
                           'wasm-call-stack-exhausted #'wasm-trap-message message))
        (:assert-uninstantiable
         (expect-condition (signalled #'instantiate-module)
                           'wasm-trap #'wasm-trap-message message))
        (:assert-unlinkable
         (expect-condition (signalled #'instantiate-module)
                           'wasm-link-error #'wasm-link-error-message message))
        (:assert-invalid
         (expect-condition (signalled (lambda () (validate-module (command-module command))))
                           'wasm-validation-error #'wasm-validation-error-message message))
        (:assert-malformed
         (let ((c (signalled (lambda ()
                               (ecase (wast-command-module-form command)
                                 ((:quote :binary) (command-module command))
                                 (:text (wast-command-module command)))))))
           (if (typep c '(or wat-syntax-error wasm-binary-error))
               t
               (values nil (if c (reason-text c) "module read without error")))))))))

(defun source-commands (source)
  (etypecase source
    (list source)
    ((or string pathname) (read-wast source))))

(defun run-wast (source engine &key name registry output)
  "Run the .wast SOURCE (a pathname, script text or a list of wast-command) against
ENGINE. REGISTRY: alist (name . instance) of more modules to import from. OUTPUT:
stream for the spectest prints. Returns a wast-report; no condition escapes."
  (let ((report (make-instance 'wast-report
                               :name (or name
                                         (and (pathnamep source) (file-namestring source))
                                         "wast"))))
    (multiple-value-bind (commands read-error)
        (handler-case (source-commands source)
          (serious-condition (c) (values nil c)))
      (if read-error
          (record-command report :script
                          (and (typep read-error 'wat-syntax-error)
                               (wat-syntax-error-line read-error))
                          nil (reason-text read-error))
          (let ((run (make-wast-run engine registry
                                    (handler-case (make-spectest engine :output output)
                                      (serious-condition () nil)))))
            (dolist (command commands)
              (multiple-value-bind (passed reason)
                  (handler-case (run-command run command)
                    (serious-condition (c) (values nil (reason-text c))))
                (record-command report (wast-command-kind command) (wast-command-line command)
                                passed (or reason "failed")))))))
    report))

(defun run-wast-files (files engine &key registry output)
  "One wast-report per file of FILES."
  (mapcar (lambda (file) (run-wast file engine :registry registry :output output))
          files))
