(in-package #:wasm-protocol)

;;; Slice 5: the debugger (protocol), wasm-protocol#19 and #18. Calls, frames,
;;; stops and restarts, stepping and breakpoints, interrupt, redefinition of a
;;; live instance, the type index space. *CURRENT-CALL* and WASM-STOP are in
;;; engine-conditions.lisp (traps and host errors are stops).

;;; Calls

(defclass wasm-call () ()
  (:documentation "A running call of an engine: its frames, bounds and depth.
Engines subclass it."))

(defgeneric call-engine (call)
  (:documentation "Engine: the engine CALL runs on."))

(defgeneric call-fuel (call)
  (:documentation "Engine: the fuel CALL has left, or NIL (no bound)."))

(defgeneric (setf call-fuel) (fuel call)
  (:documentation "Engine: set the fuel CALL has left."))

(defgeneric call-max-depth (call)
  (:documentation "Engine: CALL's depth bound."))

(defgeneric (setf call-max-depth) (max-depth call)
  (:documentation "Engine: set CALL's depth bound."))

(defgeneric call-depth (call)
  (:documentation "Engine: the number of frames of CALL."))

(defgeneric engine-calls (engine)
  (:documentation "Engine: the calls running on ENGINE. Default: ().")
  (:method ((engine wasm-engine))
    '()))

(defun reserved-not-supported (operation)
  (error 'wasm-not-supported :operation operation
                             :capability (operation-capability operation)))

(defgeneric call-frames (call &key start end)
  (:documentation "Engine (:live-frames): CALL's frames, innermost first, from
START (default 0) below END (default all).")
  (:method (call &key start end)
    (declare (ignore call start end))
    (reserved-not-supported 'call-frames)))

(defgeneric interrupt-call (call)
  (:documentation "Engine (:interrupt): stop CALL, from any thread; it signals
wasm-interrupted at its next instruction.")
  (:method (call)
    (declare (ignore call))
    (reserved-not-supported 'interrupt-call)))

;;; Frames

(defclass wasm-frame () ()
  (:documentation "A frame of a stopped call. Engines subclass it."))

(defgeneric frame-call (frame) (:documentation "Engine: FRAME's call."))
(defgeneric frame-instance (frame) (:documentation "Engine: FRAME's instance."))
(defgeneric frame-function (frame) (:documentation "Engine: FRAME's function-extern."))
(defgeneric frame-func (frame)
  (:documentation "Engine: the func node FRAME runs (the body it entered with)."))
(defgeneric frame-instruction (frame)
  (:documentation "Engine: the instruction FRAME stopped at, or NIL at the end of a body."))
(defgeneric frame-path (frame)
  (:documentation "Engine: where in its func FRAME stopped, e.g. (:body 2)."))
(defgeneric frame-locals (frame)
  (:documentation "Engine: FRAME's local values, params first, as a list."))
(defgeneric frame-operands (frame)
  (:documentation "Engine: FRAME's operand stack, bottom first, as a list."))
(defgeneric frame-entry-p (frame)
  (:documentation "Engine: true for a frame entered from Lisp: the outermost
one, or one a host function called back into."))
(defgeneric frame-live-p (frame)
  (:documentation "Engine: true while FRAME's activation is on its call's stack."))

(defgeneric frame-local (frame local)
  (:documentation "The value of LOCAL (an index or a name string) of FRAME. The
protocol turns a name into the index and refuses an unknown local; engine methods
receive the index and must not specialise LOCAL."))

(defgeneric (setf frame-local) (value frame local)
  (:documentation "Set LOCAL of FRAME. The protocol resolves LOCAL and converts
VALUE against the local's type; engine methods receive the index and the wasm
value and must not specialise VALUE or LOCAL."))

(defun frame-func-params (func)
  (let ((use (func-type-use func)))
    (and use (type-use-params use))))

(defun frame-local-entries (frame)
  "(name . val-type) of FRAME's params, then its locals."
  (let ((func (frame-func frame)))
    (append (frame-func-params func) (func-locals func))))

(defun frame-local-names (frame)
  "The names of FRAME's locals (params first); NIL for an unnamed one."
  (mapcar #'car (frame-local-entries frame)))

(defun frame-local-types (frame)
  "The val-types of FRAME's locals (params first)."
  (mapcar #'cdr (frame-local-entries frame)))

(defun frame-local-index (frame local)
  "The index of LOCAL (an index or a name) in FRAME, or a wasm-access-error."
  (let* ((names (frame-local-names frame))
         (n (typecase local
              (string (position local names :test #'equal))
              (integer local))))
    (if (and n (< -1 n (length names)))
        n
        (access-error frame "unknown local ~A" local))))

(defmethod frame-local :around ((frame wasm-frame) local)
  (call-next-method frame (frame-local-index frame local)))

(defmethod (setf frame-local) :around (value (frame wasm-frame) local)
  (let ((n (frame-local-index frame local)))
    (call-next-method (to-wasm-value value (nth n (frame-local-types frame))
                                     (instance-module (frame-instance frame)))
                      frame n)))

(defun frame-func-index (frame)
  "An idx of FRAME's func in its instance's function index space (imports
first), or NIL."
  (let* ((func (frame-func frame))
         (name (func-name func))
         (space (gethash :func (build-spaces (module-fields
                                              (instance-module (frame-instance frame))))))
         (n (or (position func space)
                ;; A redefined func: the frame keeps the node it entered with.
                (and name (position-if (lambda (node)
                                         (and (typep node 'func) (equal name (func-name node))))
                                       space)))))
    (and n (make-idx n :name name))))

(defun frame-description (frame)
  "Where FRAME is, as a trap report says it: func <index>[ $name][, <op>][ (<path>)]."
  (with-output-to-string (s)
    (write-where s (frame-func frame) (frame-func-index frame)
                 (frame-instruction frame) (frame-path frame))))

(defgeneric engine-eval-in-frame (frame instructions)
  (:documentation "Engine (:live-frames): run INSTRUCTIONS (typed by the protocol)
in FRAME; a list of the values left. The engine refuses a call of another thread."))

(defun node-list-p (source)
  "SOURCE is a list of nodes (NIL included): every element a wasm-node. Any
other list is forms."
  (and (listp source) (every (lambda (x) (typep x 'wasm-node)) source)))

(defgeneric eval-in-frame (frame source)
  (:documentation "Run SOURCE in FRAME: WAT instructions (ids of FRAME's locals
and its module resolve), or a list of instruction nodes. The protocol checks the
engine's :live-frames, reads and types SOURCE with FRAME's locals (a sequence
that takes operands: wasm-validation-error), then calls ENGINE-EVAL-IN-FRAME.")
  (:method (frame source)
    (declare (ignore frame source))
    (reserved-not-supported 'eval-in-frame))
  (:method ((frame wasm-frame) source)
    (let* ((instance (frame-instance frame))
           (module (instance-module instance)))
      (require-capability (instance-engine instance) :live-frames 'eval-in-frame)
      (let ((instructions
              (if (node-list-p source)
                  source
                  (multiple-value-bind (object kind)
                      (read-wat-input source :module module :func (frame-func frame))
                    (unless (eq kind :instructions)
                      (access-error frame "not instructions"))
                    object))))
        (let ((params (nth-value 1 (type-instructions instructions
                                                      :module module
                                                      :locals (frame-local-types frame)))))
          (when params
            (error 'wasm-validation-error :message "type mismatch"
                                          :path '(:instructions)
                                          :expected params :actual '())))
        (engine-eval-in-frame frame instructions)))))

;;; Stops: breaks

(define-condition wasm-break (wasm-stop)
  ((word :initform "break" :reader wasm-break-word))
  (:report (lambda (c s) (report-break c s)))
  (:documentation "A stop that is not an error: a step or a breakpoint. Signalled
with SIGNAL; unhandled, the call goes on."))

(define-condition wasm-stepped (wasm-break)
  ((word :initform "stepped"))
  (:documentation "The call stopped after a step."))

(define-condition wasm-breakpoint-reached (wasm-break)
  ((word :initform "breakpoint")
   (breakpoint :initarg :breakpoint :initform nil :reader wasm-break-breakpoint))
  (:documentation "The call reached BREAKPOINT."))

(defun break-frame (condition)
  "The innermost frame of CONDITION's call, or NIL; never signals."
  (let ((call (wasm-stop-call condition)))
    (and call (ignore-errors (first (call-frames call :end 1))))))

(defun report-break (condition stream)
  (write-string (wasm-break-word condition) stream)
  (let* ((frame (break-frame condition))
         (where (and frame (ignore-errors (frame-description frame)))))
    (when where
      (format stream ": ~A" where))))

;;; Restarts

(defun invoke-stop-restart (name condition &rest arguments)
  "Invoke restart NAME found for CONDITION with ARGUMENTS; control-error without one."
  (let ((restart (find-restart name condition)))
    (unless restart
      (error 'control-error))
    (apply #'invoke-restart restart arguments)))

(defun check-frame-live (frame)
  (unless (frame-live-p frame)
    (access-error frame "frame is not live")))

(defun retry-instruction (&optional condition)
  "Run the stopped instruction (or host function) again."
  (invoke-stop-restart 'retry-instruction condition))

(defun restart-frame (frame &optional condition)
  "Run FRAME again from its entry, with the arguments it entered with."
  (check-frame-live frame)
  (invoke-stop-restart 'restart-frame condition frame))

(defun return-from-frame (frame values &optional condition)
  "Return VALUES (Lisp values, converted against FRAME's results) from FRAME."
  (check-frame-live frame)
  (let ((restart (find-restart 'return-from-frame condition)))
    (unless restart
      (error 'control-error))
    (invoke-restart restart frame
                    (to-wasm-values values
                                    (func-type-results (extern-type (frame-function frame)))
                                    :noun "result"))))

(defun step-into (&optional condition)
  "Go on to the next instruction, into calls."
  (invoke-stop-restart 'step-into condition))

(defun step-over (&optional condition)
  "Go on to the next instruction of this frame."
  (invoke-stop-restart 'step-over condition))

(defun step-out (&optional condition)
  "Go on until this frame returns."
  (invoke-stop-restart 'step-out condition))

;;; Stepping and breakpoints

(defclass wasm-breakpoint ()
  ((function :initarg :function :initform nil :reader breakpoint-function)
   (instruction :initarg :instruction :initform nil :reader breakpoint-instruction))
  (:documentation "A breakpoint on FUNCTION at INSTRUCTION (a node of its body), or
at its entry when INSTRUCTION is NIL. Engines may subclass it."))

(defgeneric step-call (function args &key fuel max-depth on-start)
  (:documentation "Engine (:step): call FUNCTION with ARGS (wasm values),
signalling wasm-stepped before its first instruction. ON-START as in
CALL-FUNCTION, before that signal. A list of values.")
  (:method (function args &key fuel max-depth on-start)
    (declare (ignore function args fuel max-depth on-start))
    (reserved-not-supported 'step-call)))

(defgeneric add-breakpoint (function &optional instruction)
  (:documentation "Engine (:step): a wasm-breakpoint on FUNCTION at INSTRUCTION.")
  (:method (function &optional instruction)
    (declare (ignore function instruction))
    (reserved-not-supported 'add-breakpoint)))

(defgeneric remove-breakpoint (breakpoint)
  (:documentation "Engine (:step): remove BREAKPOINT.")
  (:method (breakpoint)
    (declare (ignore breakpoint))
    (reserved-not-supported 'remove-breakpoint)))

(defgeneric engine-breakpoints (engine)
  (:documentation "Engine: ENGINE's breakpoints. Default: ().")
  (:method ((engine wasm-engine))
    '()))

;;; Redefinition of a live instance

(defgeneric engine-redefine-fields (instance fields replaces module)
  (:documentation "Engine (:redefine): add FIELDS to INSTANCE, each NEW of REPLACES
((NEW . OLD) ...) in OLD's place. MODULE is the merged module, validated."))

(defun live-type-changed-p (new old new-ctx old-ctx)
  "True when NEW redefining OLD changes a type a live instance relies on. Sizes
of tables and memories may change; a bad type index is the validator's. Each
side's types are read in its own context."
  (let ((mine (ctx-types new-ctx))
        (theirs (ctx-types old-ctx)))
    (typecase new
      (func (let ((a (func-sig-or-nil new-ctx new))
                  (b (func-sig-or-nil old-ctx old)))
              (and a b (not (func-types-equivalent-across-p a mine b theirs)))))
      (table (not (same-types-across-p (list (table-ref-type new)) mine
                                       (list (table-ref-type old)) theirs)))
      ((or memory element-segment data-segment) nil)
      (t (type-changed-p new old new-ctx old-ctx)))))

(defun refuse-live-changes (instance module fields replaces)
  (dolist (field fields)
    (typecase field
      (wasm-import (access-error instance "cannot add an import to a live instance"))
      (start (access-error instance "cannot add a start to a live instance"))))
  (when replaces
    (let ((new-ctx (make-context (merge-fields (module-fields module) fields replaces) module))
          (old-ctx (make-context (module-fields module) module)))
      (with-identity-caches
          (loop for (new . old) in replaces
                      when (live-type-changed-p new old new-ctx old-ctx)
                        do (access-error instance "type of a live field cannot change"))))))

(defgeneric redefine-fields (instance source &key replaces)
  (:documentation "Add or redefine fields of the live INSTANCE. SOURCE: WAT module
fields (read with :redefine against the instance's module) or a list of field
nodes with REPLACES ((NEW . OLD) ...). The protocol checks :redefine, refuses
imports, starts and type changes (wasm-access-error), validates, then calls
ENGINE-REDEFINE-FIELDS with a fresh merged module, which becomes the instance's
module. A wasm-trap signalled by the engine (an active segment out of bounds)
makes the merged module the instance's module before any handler runs; any
other error leaves the old one. Returns the fields. A type inside a (rec ...)
group cannot be redefined: a group has no name to replace, and a type name it
repeats is a duplicate (wat-syntax-error); add the new types under new names.")
  (:method (instance source &key replaces)
    (declare (ignore instance source replaces))
    (reserved-not-supported 'redefine-fields))
  (:method ((instance wasm-instance) source &key replaces)
    (require-capability (instance-engine instance) :redefine 'redefine-fields)
    (let ((module (instance-module instance))
          (fields source))
      (unless (node-list-p source)
        (multiple-value-bind (read kind read-replaces)
            (read-wat-input source :module module :redefine t)
          (unless (eq kind :fields)
            (access-error instance "not module fields"))
          (setf fields read
                replaces read-replaces)))
      (refuse-live-changes instance module fields replaces)
      (validate-fields fields module :replaces replaces)
      (let ((merged (make-instance 'wasm-module
                                   :name (module-name module)
                                   :fields (merge-fields (module-fields module) fields replaces))))
        ;; A trap here comes from an active segment: the engine installed the
        ;; functions and globals before it (#22), so the instance runs MERGED.
        (handler-bind ((wasm-trap (lambda (c)
                                    (declare (ignore c))
                                    (setf (slot-value instance 'module) merged))))
          (engine-redefine-fields instance fields replaces merged))
        (setf (slot-value instance 'module) merged)
        fields))))

;;; #18: the type index space

(defun module-type-space (module)
  "A fresh simple-vector of the composite types (func-type, struct-type,
array-type) of MODULE's type index space: its type definitions (rec groups
flattened), then the implicit types of inline type uses, as WRITE-WASM numbers
them. MODULE is not modified."
  (map 'simple-vector #'type-def-type (type-space (module-fields module))))
