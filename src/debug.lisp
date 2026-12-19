(in-package #:wasm-protocol)

;;; Slice 5: the debugger (protocol), wasm-protocol#19 and #18.
;;; Contract stub: to implement.

(defvar *current-call* nil
  "The innermost wasm-call running on this thread, or NIL.")

;;; Stops (shells)

(define-condition wasm-stop () ())
(define-condition wasm-break () ())
(define-condition wasm-stepped () ())
(define-condition wasm-breakpoint-reached () ())
(define-condition wasm-interrupted () ())

(defgeneric wasm-stop-call (condition))
(defgeneric wasm-break-breakpoint (condition))

;;; Calls, frames, breakpoints (shells)

(defclass wasm-call () ())
(defclass wasm-frame () ())
(defclass wasm-breakpoint () ())

(defgeneric call-engine (call))
(defgeneric call-fuel (call))
(defgeneric (setf call-fuel) (fuel call))
(defgeneric call-max-depth (call))
(defgeneric (setf call-max-depth) (max-depth call))
(defgeneric call-depth (call))
(defgeneric engine-calls (engine))

(defgeneric frame-call (frame))
(defgeneric frame-instance (frame))
(defgeneric frame-function (frame))
(defgeneric frame-func (frame))
(defgeneric frame-instruction (frame))
(defgeneric frame-path (frame))
(defgeneric frame-locals (frame))
(defgeneric frame-local (frame local))
(defgeneric (setf frame-local) (value frame local))
(defgeneric frame-operands (frame))
(defgeneric frame-entry-p (frame))
(defgeneric frame-live-p (frame))
(defgeneric eval-in-frame (frame source))
(defgeneric engine-eval-in-frame (frame instructions))

(defgeneric breakpoint-function (breakpoint))
(defgeneric breakpoint-instruction (breakpoint))
(defgeneric add-breakpoint (function &optional instruction))
(defgeneric remove-breakpoint (breakpoint))
(defgeneric engine-breakpoints (engine))

(defgeneric engine-redefine-fields (instance fields replaces module))

;;; The reserved operations of slice 4, with their slice-5 lambda lists.
;;; Defaults as in slice 4: wasm-not-supported.

(defun reserved-not-supported (operation)
  (error 'wasm-not-supported :operation operation
                             :capability (operation-capability operation)))

(defgeneric call-frames (call &key start end)
  (:method (call &key start end)
    (declare (ignore call start end))
    (reserved-not-supported 'call-frames)))

(defgeneric step-call (function args &key fuel max-depth)
  (:method (function args &key fuel max-depth)
    (declare (ignore function args fuel max-depth))
    (reserved-not-supported 'step-call)))

(defgeneric interrupt-call (call)
  (:method (call)
    (declare (ignore call))
    (reserved-not-supported 'interrupt-call)))

(defgeneric redefine-fields (instance source &key replaces)
  (:method (instance source &key replaces)
    (declare (ignore instance source replaces))
    (reserved-not-supported 'redefine-fields)))

;;; Protocol functions

(defun not-implemented (name)
  (error "not implemented: ~(~A~)" name))

(defun frame-local-names (frame)
  (declare (ignore frame))
  (not-implemented 'frame-local-names))

(defun frame-local-types (frame)
  (declare (ignore frame))
  (not-implemented 'frame-local-types))

(defun frame-description (frame)
  (declare (ignore frame))
  (not-implemented 'frame-description))

(defun retry-instruction (&optional condition)
  (declare (ignore condition))
  (not-implemented 'retry-instruction))

(defun restart-frame (frame &optional condition)
  (declare (ignore frame condition))
  (not-implemented 'restart-frame))

(defun return-from-frame (frame values &optional condition)
  (declare (ignore frame values condition))
  (not-implemented 'return-from-frame))

(defun step-into (&optional condition)
  (declare (ignore condition))
  (not-implemented 'step-into))

(defun step-over (&optional condition)
  (declare (ignore condition))
  (not-implemented 'step-over))

(defun step-out (&optional condition)
  (declare (ignore condition))
  (not-implemented 'step-out))

(defun module-type-space (module)
  (declare (ignore module))
  (not-implemented 'module-type-space))
