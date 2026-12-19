(in-package #:wasm-protocol/debug-tests)

;;; Slice 5: exports, capability rows, not-supported defaults, stop conditions.

(defparameter *slice-5-exports*
  '("WASM-CALL" "CALL-ENGINE" "CALL-FUEL" "CALL-MAX-DEPTH" "CALL-DEPTH" "*CURRENT-CALL*"
    "ENGINE-CALLS" "CALL-FRAMES"
    "WASM-FRAME" "FRAME-CALL" "FRAME-INSTANCE" "FRAME-FUNCTION" "FRAME-FUNC"
    "FRAME-INSTRUCTION" "FRAME-PATH" "FRAME-LOCALS" "FRAME-LOCAL" "FRAME-LOCAL-NAMES"
    "FRAME-LOCAL-TYPES" "FRAME-OPERANDS" "FRAME-ENTRY-P" "FRAME-LIVE-P"
    "FRAME-DESCRIPTION" "EVAL-IN-FRAME" "ENGINE-EVAL-IN-FRAME"
    "RETRY-INSTRUCTION" "RESTART-FRAME" "RETURN-FROM-FRAME" "STEP-INTO" "STEP-OVER"
    "STEP-OUT"
    "STEP-CALL" "WASM-BREAKPOINT" "BREAKPOINT-FUNCTION" "BREAKPOINT-INSTRUCTION"
    "ADD-BREAKPOINT" "REMOVE-BREAKPOINT" "ENGINE-BREAKPOINTS" "INTERRUPT-CALL"
    "REDEFINE-FIELDS" "ENGINE-REDEFINE-FIELDS" "MODULE-TYPE-SPACE"
    "WASM-STOP" "WASM-STOP-CALL" "WASM-INTERRUPTED" "WASM-BREAK" "WASM-STEPPED"
    "WASM-BREAKPOINT-REACHED" "WASM-BREAK-BREAKPOINT")
  "Every name slice 5 adds or specifies.")

(deftest debug-exports
  (dolist (name *slice-5-exports*)
    (ok (eq :external (nth-value 1 (find-symbol name "WASM-PROTOCOL")))
        (format nil "~A is exported" name)))
  (dolist (name '("WASM-CALL" "WASM-FRAME" "WASM-BREAKPOINT"))
    (ok (find-class (find-symbol name "WASM-PROTOCOL") nil) (format nil "class ~A" name)))
  (ok (null (symbol-value '*current-call*)) "*current-call* is NIL outside a call")
  (dolist (name '("CALL-ENGINE" "CALL-FUEL" "CALL-MAX-DEPTH" "CALL-DEPTH" "ENGINE-CALLS"
                  "CALL-FRAMES" "FRAME-CALL" "FRAME-INSTANCE" "FRAME-FUNCTION" "FRAME-FUNC"
                  "FRAME-INSTRUCTION" "FRAME-PATH" "FRAME-LOCALS" "FRAME-LOCAL"
                  "FRAME-OPERANDS" "FRAME-ENTRY-P" "FRAME-LIVE-P" "EVAL-IN-FRAME"
                  "ENGINE-EVAL-IN-FRAME" "STEP-CALL" "ADD-BREAKPOINT" "REMOVE-BREAKPOINT"
                  "ENGINE-BREAKPOINTS" "INTERRUPT-CALL" "REDEFINE-FIELDS"
                  "ENGINE-REDEFINE-FIELDS"))
    (ok (typep (fdefinition (find-symbol name "WASM-PROTOCOL")) 'generic-function)
        (format nil "~A is a generic function" name)))
  (dolist (name '("CALL-FUEL" "CALL-MAX-DEPTH" "FRAME-LOCAL"))
    (ok (fboundp (list 'setf (find-symbol name "WASM-PROTOCOL")))
        (format nil "(setf ~A)" name))))

(deftest debug-capability-rows
  (ok (equal '(:fuel :live-frames :step :interrupt :redefine :snapshot) (known-capabilities)))
  (ok (equal '(call-frames eval-in-frame restart-frame return-from-frame)
             (capability-operations :live-frames)))
  (ok (equal '(step-call add-breakpoint remove-breakpoint) (capability-operations :step)))
  (ok (equal '(interrupt-call) (capability-operations :interrupt)))
  (ok (equal '(redefine-fields) (capability-operations :redefine)))
  (loop for (operation capability)
          in '((call-frames :live-frames) (eval-in-frame :live-frames)
               (restart-frame :live-frames) (return-from-frame :live-frames)
               (step-call :step) (add-breakpoint :step) (remove-breakpoint :step)
               (interrupt-call :interrupt) (redefine-fields :redefine))
        do (ok (eq capability (operation-capability operation))
               (format nil "~(~A~) needs ~S" operation capability))))

(deftest debug-defaults-not-supported
  (let ((call (make-instance 'bare-call))
        (function (make-instance 'bare-func)))
    (ok (not-supported-p (caught (call-frames call)) 'call-frames :live-frames))
    (ok (not-supported-p (caught (call-frames call :start 1 :end 2)) 'call-frames :live-frames))
    (ok (not-supported-p (caught (step-call function '())) 'step-call :step))
    (ok (not-supported-p (caught (step-call function '() :fuel 10 :max-depth 5))
                         'step-call :step))
    (ok (not-supported-p (caught (add-breakpoint function)) 'add-breakpoint :step))
    (ok (not-supported-p (caught (add-breakpoint function '(:body 0))) 'add-breakpoint :step))
    (ok (not-supported-p (caught (remove-breakpoint (make-instance 'wasm-breakpoint)))
                         'remove-breakpoint :step))
    (ok (not-supported-p (caught (interrupt-call call)) 'interrupt-call :interrupt))
    (ok (null (engine-calls (make-instance 'bare-engine))) "engine-calls: default ()")
    (ok (null (engine-breakpoints (make-instance 'bare-engine))) "engine-breakpoints: default ()")))

(deftest debug-protocol-operations-check-capability
  (let* ((frame (stop-frame *avg* :at 2 :locals '(10 0) :capabilities '()))
         (engine (frame-engine frame)))
    (ok (not-supported-p (caught (eval-in-frame frame "(local.get 0)")) 'eval-in-frame :live-frames)
        "eval-in-frame checks the frame's engine first")
    (ok (not-supported-p (caught (redefine-fields (frame-instance frame) "(func $g)"))
                         'redefine-fields :redefine)
        "redefine-fields checks the instance's engine first")
    (ok (not-supported-p (caught (redefine-fields (frame-instance frame) '() :replaces '()))
                         'redefine-fields :redefine))
    (ok (null (stub-log engine)) "the engine is not called")
    (ok (not-supported-p (caught (invoke (frame-instance frame) (frame-function frame) '(1 2)
                                         :step t))
                         'invoke :step)
        "invoke :step needs :step")
    (ok (null (logged engine :step-call)))))

(deftest debug-stop-conditions
  (ok (subtypep 'wasm-trap 'wasm-stop) "a trap is a stop")
  (ok (subtypep 'wasm-trap 'wasm-error))
  (ok (subtypep 'wasm-host-error 'wasm-stop) "a host error is a stop")
  (ok (subtypep 'wasm-host-error 'wasm-error))
  (ok (subtypep 'wasm-interrupted 'wasm-trap))
  (ok (subtypep 'wasm-break 'wasm-stop))
  (ok (subtypep 'wasm-break 'condition))
  (ok (not (subtypep 'wasm-break 'error)) "a break is not an error")
  (ok (not (subtypep 'wasm-break 'warning)))
  (ok (subtypep 'wasm-stepped 'wasm-break))
  (ok (subtypep 'wasm-breakpoint-reached 'wasm-break))
  (ok (not (subtypep 'wasm-stop 'error)) "wasm-stop is a mixin")
  (let ((call (make-instance 'bare-call))
        (breakpoint (make-instance 'wasm-breakpoint)))
    (ok (eq call (wasm-stop-call (make-condition 'wasm-integer-divide-by-zero :call call))))
    (ok (null (wasm-stop-call (make-condition 'wasm-unreachable))) "no call: NIL")
    (ok (eq call (wasm-stop-call (make-condition 'wasm-host-error :call call))))
    (ok (null (wasm-stop-call (make-condition 'wasm-host-error))))
    (ok (eq call (wasm-stop-call (make-condition 'wasm-interrupted :call call))))
    (ok (eq call (wasm-stop-call (make-condition 'wasm-stepped :call call))))
    (ok (eq breakpoint
            (wasm-break-breakpoint (make-condition 'wasm-breakpoint-reached
                                                   :call call :breakpoint breakpoint))))
    (ok (equal "interrupted" (wasm-trap-message (make-condition 'wasm-interrupted))))
    (ok (starts-with "interrupted" (princ-to-string (make-condition 'wasm-interrupted))))
    (ok (null (signal (make-condition 'wasm-stepped :call call)))
        "an unhandled break: SIGNAL returns")))

(deftest debug-break-reports
  (let* ((frame (stop-frame *avg* :at 2 :locals '(10 0)))
         (call (frame-call frame)))
    (ok (equal "stepped: func 0 $avg, i32.div_s (body 2)"
               (princ-to-string (make-condition 'wasm-stepped :call call))))
    (ok (equal "breakpoint: func 0 $avg, i32.div_s (body 2)"
               (princ-to-string (make-condition 'wasm-breakpoint-reached
                                                :call call
                                                :breakpoint (make-instance 'wasm-breakpoint)))))))

(deftest debug-breakpoint-class
  (let* ((function (make-instance 'bare-func))
         (node (first (read-wat-input "nop")))
         (breakpoint (make-instance 'wasm-breakpoint :function function :instruction node)))
    (ok (eq function (breakpoint-function breakpoint)))
    (ok (eq node (breakpoint-instruction breakpoint)))
    (ok (null (breakpoint-instruction (make-instance 'wasm-breakpoint :function function)))
        "no instruction: NIL (the entry of every call)")))
