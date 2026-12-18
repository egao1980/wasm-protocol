(in-package #:wasm-protocol)

;;; Slice 4: engine capabilities and the reserved operations of #2 and #3.
;;; Contract stub: to implement.

(defparameter *engine-capabilities*
  '((:fuel "Calls take a fuel bound (:fuel of invoke / call-function, engine-fuel); running out signals wasm-fuel-exhausted")
    (:live-frames "A trap or host error leaves the frames of the stopped call readable while it is signalled"
                  call-frames)
    (:step "Step into, over, out; breakpoints" step-call)
    (:interrupt "Stop a running call from another thread; it stops as a trap does" interrupt-call)
    (:redefine "Add or redefine fields of a live instance; running callers see a redefined function"
               redefine-fields)
    (:snapshot "Save an idle instance as a standard module" snapshot-instance))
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

(defmacro define-reserved-operation (name)
  `(defgeneric ,name (object &rest args)
     (:documentation ,(format nil "Reserved for #2 / #3 (~(~A~)); the default signals wasm-not-supported." name))
     (:method (object &rest args)
       (declare (ignore object args))
       (error 'wasm-not-supported :operation ',name
                                  :capability (operation-capability ',name)))))

(define-reserved-operation call-frames)
(define-reserved-operation step-call)
(define-reserved-operation interrupt-call)
(define-reserved-operation redefine-fields)
(define-reserved-operation snapshot-instance)
