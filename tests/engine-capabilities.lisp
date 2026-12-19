(in-package #:wasm-protocol/engine-tests)

;;; Slice 4: capabilities and the reserved operations of #2 and #3.

(defparameter *reserved*
  '((call-frames :live-frames)
    (step-call :step ())
    (interrupt-call :interrupt)
    (redefine-fields :redefine "")
    (snapshot-instance :snapshot))
  "(operation capability . more-arguments) of every reserved operation; slice 5
gave step-call and redefine-fields their lambda lists.")

(deftest capability-table
  (ok (equal '(:fuel :live-frames :step :interrupt :redefine :snapshot) (known-capabilities))
      "the keywords, in table order")
  (dolist (capability (known-capabilities))
    (ok (stringp (capability-description capability)) (format nil "~S has a description" capability))
    (ok (assoc capability *engine-capabilities*)))
  (ok (null (capability-operations :fuel)) ":fuel describes behaviour")
  (dolist (row *reserved*)
    (ok (member (first row) (capability-operations (second row))))
    (ok (eq (second row) (operation-capability (first row)))))
  (ok (null (capability-description :no-such-capability)))
  (ok (null (operation-capability 'invoke)) "invoke needs no capability of its own"))

(deftest engines-report-capabilities
  (ok (null (engine-capabilities (make-instance 'bare-engine))) "default: none")
  (ok (equal '(:fuel) (engine-capabilities (engine))))
  (ok (engine-capability-p (engine) :fuel))
  (ng (engine-capability-p (engine) :snapshot))
  (ng (engine-capability-p (engine :capabilities '()) :fuel))
  (ok (null (require-capability (engine) :fuel)) "no condition when present")
  (let ((c (caught (require-capability (engine) :snapshot 'snapshot-instance))))
    (ok (typep c 'wasm-not-supported))
    (ok (and (typep c 'wasm-not-supported)
             (eq 'snapshot-instance (wasm-not-supported-operation c))
             (eq :snapshot (wasm-not-supported-capability c)))))
  (let ((c (caught (require-capability (engine) :step))))
    (ok (and (typep c 'wasm-not-supported)
             (eq :step (wasm-not-supported-operation c)))
        "the operation defaults to the capability")))

(deftest reserved-operations-not-supported
  (let ((instance (inst "(module)")))
    (dolist (row *reserved*)
      (let ((c (condition-of (lambda () (apply (first row) instance (cddr row))))))
        (ok (typep c 'wasm-not-supported) (format nil "~(~A~) signals wasm-not-supported" (first row)))
        (ok (and (typep c 'wasm-not-supported)
                 (eq (first row) (wasm-not-supported-operation c))
                 (eq (second row) (wasm-not-supported-capability c))))))
    (ok (typep (caught (redefine-fields instance '() :replaces '())) 'wasm-not-supported)
        "more arguments are accepted")))

(deftest fuel-needs-its-capability
  (let* ((instance (inst "(module (func (export `one`) (result i32) (i32.const 1)))"
                         :engine (engine :capabilities '())))
         (c (caught (invoke instance "one" '() :fuel 10))))
    (ok (typep c 'wasm-not-supported))
    (ok (and (typep c 'wasm-not-supported)
             (eq 'invoke (wasm-not-supported-operation c))
             (eq :fuel (wasm-not-supported-capability c))))
    (ok (equal '(1) (invoke instance "one" '())) "without :fuel the call runs")
    (ok (equal '(1) (invoke instance "one" '() :fuel nil)) ":fuel NIL is no bound")))
