(in-package #:wasm-protocol/debug-tests)

;;; Stub engines for slice 5: canned calls and frames over plain data, so the
;;; protocol's part of the debugger is tested without an interpreter. Each
;;; engine generic function a stub implements records what it receives in its
;;; engine's log. The stub frame's FRAME-LOCAL takes integer locals only: names
;;; are the protocol's.

(defparameter *all-capabilities* '(:fuel :live-frames :step :interrupt :redefine))

(defclass stub-engine (wasm-engine)
  ((capability-list :initarg :capabilities :initform *all-capabilities*
                    :reader stub-capability-list)
   (log :initform '() :accessor stub-log)))

(defmethod engine-capabilities ((engine stub-engine))
  (stub-capability-list engine))

(defun note (engine &rest entry)
  (push entry (stub-log engine)))

(defun logged (engine key)
  "The entries of ENGINE's log that start with KEY, oldest first, without KEY."
  (mapcar #'rest (reverse (remove-if-not (lambda (entry) (eq key (first entry)))
                                         (stub-log engine)))))

(defclass bare-engine (wasm-engine) ()
  (:documentation "An engine that defines nothing: the protocol's defaults."))

(defclass bare-func (function-extern) ())
(defclass bare-call (wasm-call) ())

(defclass stub-instance (wasm-instance) ())

(defun func-type-of (params results)
  "A func-type [PARAMS] -> [RESULTS] (type keywords), through the public interface."
  (host-function-type (make-host-function (list params results) (constantly nil))))

(defclass stub-func (function-extern)
  ((engine :initarg :engine :reader stub-func-engine)
   (type :initarg :type :reader stub-func-type)))

(defmethod extern-type ((function stub-func))
  (stub-func-type function))

(defmethod step-call ((function stub-func) args &key fuel max-depth on-start)
  (note (stub-func-engine function) :step-call function args fuel max-depth)
  (when on-start (funcall on-start :the-stepped-call))
  (list 42))

(defmethod call-function ((function stub-func) args &key fuel max-depth on-start)
  (note (stub-func-engine function) :call-function function args fuel max-depth)
  (when on-start (funcall on-start :the-call))
  (list 41))

(defmethod engine-redefine-fields ((instance stub-instance) fields replaces module)
  (note (instance-engine instance) :redefine instance fields replaces module)
  instance)

(defclass stub-call (wasm-call)
  ((engine :initarg :engine :reader stub-call-engine)
   (frames :initarg :frames :initform '() :accessor stub-call-frames)
   (fuel :initarg :fuel :initform nil :accessor stub-call-fuel)
   (max-depth :initarg :max-depth :initform 100 :accessor stub-call-max-depth)
   (thread-ok :initarg :thread-ok :initform t :reader stub-call-thread-ok)))

(defmethod call-engine ((call stub-call)) (stub-call-engine call))
(defmethod call-fuel ((call stub-call)) (stub-call-fuel call))
(defmethod (setf call-fuel) (fuel (call stub-call)) (setf (stub-call-fuel call) fuel))
(defmethod call-max-depth ((call stub-call)) (stub-call-max-depth call))
(defmethod (setf call-max-depth) (max-depth (call stub-call))
  (setf (stub-call-max-depth call) max-depth))
(defmethod call-depth ((call stub-call)) (length (stub-call-frames call)))

(defmethod call-frames ((call stub-call) &key (start 0) end)
  (subseq (stub-call-frames call) start end))

(defclass stub-frame (wasm-frame)
  ((call :initarg :call :reader frame-call)
   (instance :initarg :instance :reader frame-instance)
   (function :initarg :function :reader frame-function)
   (func :initarg :func :reader frame-func)
   (instruction :initarg :instruction :reader frame-instruction)
   (path :initarg :path :reader frame-path)
   (local-vector :initarg :locals :reader stub-frame-local-vector)
   (operands :initarg :operands :initform '() :reader stub-frame-operands)
   (entry-p :initarg :entry-p :initform t :reader frame-entry-p)
   (live-p :initarg :live-p :initform t :reader frame-live-p)))

(defun frame-engine (frame)
  (instance-engine (frame-instance frame)))

(defmethod frame-locals ((frame stub-frame))
  (coerce (stub-frame-local-vector frame) 'list))

(defmethod frame-operands ((frame stub-frame))
  (copy-list (stub-frame-operands frame)))

(defmethod frame-local ((frame stub-frame) local)
  (note (frame-engine frame) :frame-local local)
  (svref (stub-frame-local-vector frame) local))

(defmethod (setf frame-local) (value (frame stub-frame) local)
  (note (frame-engine frame) :setf-frame-local value local)
  (setf (svref (stub-frame-local-vector frame) local) value))

(defmethod engine-eval-in-frame ((frame stub-frame) instructions)
  "Records the call; runs local.get and i32.const only."
  (note (frame-engine frame) :eval frame instructions)
  (unless (stub-call-thread-ok (frame-call frame))
    (error 'wasm-access-error :object frame :message "not the call's thread"))
  (let ((stack '()))
    (dolist (insn instructions (reverse stack))
      (case (instruction-op insn)
        (:local.get (push (svref (stub-frame-local-vector frame)
                                 (idx-value (first (instruction-args insn))))
                          stack))
        (:i32.const (push (first (instruction-args insn)) stack))))))

(defun stop-frame (text &key (func 0) (at 0) (path nil path-p)
                          (instruction nil instruction-p) (locals '()) (operands '())
                          (capabilities *all-capabilities*) (live t) (thread-ok t))
  "A live stub frame of a one-frame stub call, running the FUNC-th func of the
module TEXT, stopped at its body's AT-th instruction (path (:body AT)) unless
INSTRUCTION / PATH are given. LOCALS: its local values, params first."
  (let* ((engine (make-instance 'stub-engine :capabilities capabilities))
         (module (module-of text))
         (instance (make-instance 'stub-instance :engine engine :module module))
         (node (nth func (module-funcs module)))
         (use (func-type-use node))
         (cell (make-instance 'stub-func
                              :engine engine
                              :type (func-type-of
                                     (mapcar (lambda (p) (type-key (cdr p))) (type-use-params use))
                                     (mapcar #'type-key (type-use-results use)))))
         (call (make-instance 'stub-call :engine engine :thread-ok thread-ok))
         (frame (make-instance 'stub-frame
                               :call call :instance instance :function cell :func node
                               :instruction (if instruction-p instruction (nth at (func-body node)))
                               :path (if path-p path (list :body at))
                               :locals (coerce locals 'simple-vector)
                               :operands operands :live-p live)))
    (setf (stub-call-frames call) (list frame))
    frame))

(defparameter *avg*
  "(module
  (func $avg (export `avg`) (param $sum i32) (param $n i32) (result i32)
    (i32.div_s (local.get $sum) (local.get $n))))")

(defparameter *locals-module*
  "(module
  (func $f (param $sum i32) (param $n i32) (result i32) (local $tmp f32) (local i64)
    (i32.div_s (local.get $sum) (local.get $n))))"
  "Params and locals, named and not.")
