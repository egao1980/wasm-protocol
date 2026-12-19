(in-package #:wasm-protocol)

;;; Slice 4: engine capabilities; slice 5 (#19) adds the debugger operations to
;;; the rows, slice 6 the snapshot ones.

(defparameter *engine-capabilities*
  '((:fuel "Calls take a fuel bound (:fuel of invoke / call-function, engine-fuel); running out signals wasm-fuel-exhausted")
    (:live-frames "A stopped call's frames stay readable and resumable while its stop is signalled"
                  call-frames eval-in-frame restart-frame return-from-frame)
    (:step "Step into, over, out; breakpoints" step-call add-breakpoint remove-breakpoint)
    (:interrupt "Stop a running call from another thread; it stops as a trap does" interrupt-call)
    (:redefine "Add or redefine fields of a live instance; running callers see a redefined function"
               redefine-fields)
    (:snapshot "Save an idle instance as a standard module" snapshot-instance segment-dropped-p))
  "Engine capabilities: (keyword description . operations).")

(defun known-capabilities ()
  "The capability keywords, in table order."
  (mapcar #'first *engine-capabilities*))

(defun capability-description (capability)
  (second (assoc capability *engine-capabilities*)))

(defun capability-operations (capability)
  (cddr (assoc capability *engine-capabilities*)))

(defun operation-capability (operation)
  "The capability OPERATION needs, or NIL."
  (first (find-if (lambda (row) (member operation (cddr row))) *engine-capabilities*)))

(defgeneric engine-capabilities (engine)
  (:documentation "Engine: the capability keywords ENGINE has. Default: none.")
  (:method ((engine wasm-engine)) '()))

(defun engine-capability-p (engine capability)
  (and (member capability (engine-capabilities engine)) t))

(defun require-capability (engine capability &optional (operation capability))
  "Signal wasm-not-supported unless ENGINE has CAPABILITY. Returns NIL."
  (unless (engine-capability-p engine capability)
    (error 'wasm-not-supported :operation operation :capability capability))
  nil)
