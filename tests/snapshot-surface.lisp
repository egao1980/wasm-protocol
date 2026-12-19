(in-package #:wasm-protocol/snapshot-tests)

;;; Slice 6: exports, the :snapshot row, not-supported, running calls,
;;; conditions and the use-null restart function.

(defparameter *slice-6-exports*
  '("SNAPSHOT-INSTANCE" "SEGMENT-DROPPED-P" "USE-NULL"
    "WASM-SNAPSHOT-ERROR" "WASM-SNAPSHOT-ERROR-INSTANCE" "WASM-SNAPSHOT-ERROR-MESSAGE"
    "WASM-CALL-RUNNING" "WASM-CALL-RUNNING-CALLS"
    "WASM-SNAPSHOT-VALUE-ERROR" "WASM-SNAPSHOT-VALUE-ERROR-EXTERN"
    "WASM-SNAPSHOT-VALUE-ERROR-INDEX" "WASM-SNAPSHOT-VALUE-ERROR-VALUE"))

(deftest snapshot-exports
  (dolist (name *slice-6-exports*)
    (ok (eq :external (nth-value 1 (find-symbol name "WASM-PROTOCOL")))
        (format nil "~A is exported" name)))
  (ok (typep #'snapshot-instance 'generic-function))
  (ok (typep #'segment-dropped-p 'generic-function))
  (ok (fboundp 'use-null) "use-null is a function")
  (dolist (name '(wasm-snapshot-error wasm-call-running wasm-snapshot-value-error))
    (ok (find-class name nil) (format nil "condition ~(~A~)" name))))

(deftest snapshot-capability-row
  (ok (equal '(snapshot-instance segment-dropped-p) (capability-operations :snapshot)))
  (ok (eq :snapshot (operation-capability 'snapshot-instance)))
  (ok (eq :snapshot (operation-capability 'segment-dropped-p)))
  (ok (stringp (capability-description :snapshot))))

(deftest snapshot-needs-its-capability
  (let ((instance (inst "(module (global (mut i32) (i32.const 1)))"
                        :engine (engine :capabilities '(:fuel)))))
    (ok (not-supported-p (caught (snapshot-instance instance)) 'snapshot-instance :snapshot)
        "an engine without :snapshot"))
  (let* ((engine (engine :capabilities '(:fuel)))
         (instance (inst "(module)" :engine engine)))
    (setf (snap-engine-running engine) (list (make-instance 'snap-call)))
    (ok (not-supported-p (caught (snapshot-instance instance)) 'snapshot-instance :snapshot)
        "the capability is checked before running calls"))
  (ok (not-supported-p (caught (snapshot-instance 42)) 'snapshot-instance :snapshot)
      "the default method (on T)")
  (ok (not-supported-p (caught (snapshot-instance (engine))) 'snapshot-instance :snapshot)
      "not an instance: the default method"))

(deftest snapshot-refuses-running-calls
  (let* ((engine (engine))
         (instance (inst "(module (global (mut i32) (i32.const 1)))" :engine engine))
         (other (inst "(module)" :engine engine))
         (call (make-instance 'snap-call)))
    (setf (snap-engine-running engine) (list call))
    (let ((c (caught (snapshot-instance instance))))
      (ok (typep c 'wasm-call-running))
      (ok (typep c 'wasm-snapshot-error))
      (ok (and (typep c 'wasm-call-running)
               (equal (list call) (wasm-call-running-calls c))))
      (ok (and (typep c 'wasm-call-running)
               (eq instance (wasm-snapshot-error-instance c))))
      (ok (and (typep c 'wasm-call-running)
               (starts-with "cannot save an instance while a call runs" (princ-to-string c))))
      (ok (and (typep c 'wasm-call-running)
               (starts-with "cannot save an instance while a call runs"
                            (wasm-snapshot-error-message c)))))
    (ok (typep (caught (snapshot-instance other)) 'wasm-call-running)
        "any running call on the engine refuses, whatever instance it runs in")
    (setf (snap-engine-running engine) '())
    (ok (typep (snapshot-instance instance) 'wasm-module) "idle again: saved")))

(deftest snapshot-condition-classes
  (ok (subtypep 'wasm-snapshot-error 'wasm-error))
  (ok (subtypep 'wasm-call-running 'wasm-snapshot-error))
  (ok (subtypep 'wasm-snapshot-value-error 'wasm-snapshot-error))
  (let* ((instance (inst "(module)"))
         (calls (list (make-instance 'snap-call)))
         (c (make-condition 'wasm-call-running :instance instance
                                               :message "cannot save an instance while a call runs"
                                               :calls calls)))
    (ok (eq instance (wasm-snapshot-error-instance c)))
    (ok (equal "cannot save an instance while a call runs" (wasm-snapshot-error-message c)))
    (ok (eq calls (wasm-call-running-calls c))))
  (let* ((instance (inst "(module (global (mut externref) (ref.null extern)))"))
         (extern (instance-extern instance :global 0))
         (c (make-condition 'wasm-snapshot-value-error :instance instance :message "m"
                                                       :extern extern :index nil :value :host)))
    (ok (eq extern (wasm-snapshot-value-error-extern c)))
    (ok (null (wasm-snapshot-value-error-index c)))
    (ok (eq :host (wasm-snapshot-value-error-value c)))
    (ok (eq instance (wasm-snapshot-error-instance c)))))

(deftest use-null-without-its-restart
  (ok (typep (caught (use-null)) 'control-error) "no restart: control-error")
  (let ((c (make-condition 'wasm-snapshot-value-error :instance nil :message "m"
                                                      :extern nil :index nil :value :host)))
    (ok (typep (caught (use-null c)) 'control-error) "none for that condition either")))
