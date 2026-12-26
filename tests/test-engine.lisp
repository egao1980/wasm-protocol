(in-package #:wasm-protocol/engine-tests)

;;; A test double for the engine protocol: a tiny tree-walking engine over a
;;; handful of instructions (constants, locals, globals, i32.add / sub / eqz /
;;; div_s, i32.load / store, call, if, unreachable, drop, ref.null, ref.func),
;;; imports and exports of every kind, active data segments and start. It
;;; recurses on the Lisp stack and is slow; it exists only to exercise the
;;; protocol. The real interpreter is egao1980/wasm-backend-lisp.
;;; Anything else (other instructions, element segments) signals a plain ERROR,
;;; which the conformance runner records as a failure.

(defparameter +page+ 65536)

(defclass test-engine (wasm-engine)
  ((capability-list :initarg :capabilities :initform '(:fuel)
                    :reader test-engine-capability-list)))

(defmethod engine-capabilities ((engine test-engine))
  (test-engine-capability-list engine))

(defclass bare-engine (wasm-engine) ()
  (:documentation "An engine that defines nothing: the protocol's defaults."))

(defun space-vector ()
  (make-array 0 :adjustable t :fill-pointer t))

(defclass test-instance (wasm-instance)
  ((funcs :initform (space-vector) :reader ti-funcs)
   (globals :initform (space-vector) :reader ti-globals)
   (memories :initform (space-vector) :reader ti-memories)
   (tables :initform (space-vector) :reader ti-tables)
   (exports :initform '() :accessor ti-exports)))

(defun space-of (instance kind)
  (ecase kind
    (:func (ti-funcs instance))
    (:global (ti-globals instance))
    (:memory (ti-memories instance))
    (:table (ti-tables instance))))

(defclass test-func (function-extern)
  ((instance :initarg :instance :reader tf-instance)
   (index :initarg :index :reader tf-index)
   (func :initarg :func :reader tf-func)))

(defclass test-global (global-extern)
  ((val-type :initarg :val-type :reader tg-val-type)
   (mutable :initarg :mutable :reader tg-mutable)
   (value :initarg :value :accessor tg-value)))

(defclass test-memory (memory-extern)
  ((octets :initarg :octets :accessor tm-octets)
   (maximum :initarg :maximum :reader tm-maximum)))

(defclass test-table (table-extern)
  ((elements :initarg :elements :accessor tt-elements)
   (maximum :initarg :maximum :reader tt-maximum)
   (ref-type :initarg :ref-type :reader tt-ref-type)))

;;; Extern types and state

(defun make-limits (minimum maximum)
  (make-instance 'limits :minimum minimum :maximum maximum))

(defmethod extern-type ((f test-func))
  (let ((use (func-type-use (tf-func f))))
    (make-instance 'func-type :params (type-use-params use)
                              :results (type-use-results use))))

(defmethod extern-type ((g test-global))
  (make-instance 'global :val-type (tg-val-type g) :mutable (tg-mutable g)))

(defmethod extern-type ((m test-memory))
  (make-instance 'memory :limits (make-limits (memory-size m) (tm-maximum m))))

(defmethod extern-type ((tb test-table))
  (make-instance 'table :limits (make-limits (table-size tb) (tt-maximum tb))
                        :ref-type (tt-ref-type tb)))

(defmethod global-value ((g test-global))
  (tg-value g))

(defmethod (setf global-value) (value (g test-global))
  (setf (tg-value g) value))

(defmethod memory-size ((m test-memory))
  (floor (length (tm-octets m)) +page+))

(defmethod memory-grow ((m test-memory) delta)
  (let* ((old (memory-size m))
         (new (+ old delta)))
    (unless (> new (or (tm-maximum m) 65536))
      (let ((octets (make-array (* new +page+) :element-type '(unsigned-byte 8)
                                               :initial-element 0)))
        (replace octets (tm-octets m))
        (setf (tm-octets m) octets)
        old))))

(defmethod memory-read ((m test-memory) address length)
  (subseq (tm-octets m) address (+ address length)))

(defmethod memory-write ((m test-memory) address octets)
  (replace (tm-octets m) octets :start1 address)
  octets)

(defmethod table-size ((tb test-table))
  (length (tt-elements tb)))

(defmethod table-grow ((tb test-table) delta &optional (init :null))
  (let* ((old (table-size tb))
         (new (+ old delta)))
    (unless (> new (or (tt-maximum tb) (1- (expt 2 32))))
      (let ((elements (make-array new :initial-element init)))
        (replace elements (tt-elements tb))
        (setf (tt-elements tb) elements)
        old))))

(defmethod table-ref ((tb test-table) index)
  (aref (tt-elements tb) index))

(defmethod (setf table-ref) (value (tb test-table) index)
  (setf (aref (tt-elements tb) index) value))

(defmethod instance-exports ((instance test-instance))
  (ti-exports instance))

(defmethod instance-extern ((instance test-instance) kind index)
  (let ((space (space-of instance kind)))
    (when (and (integerp index) (< -1 index (length space)))
      (aref space index))))

;;; Instantiation

(defun u32 (n) (ldb (byte 32 0) n))

(defun s32 (n)
  (let ((u (u32 n)))
    (if (logbitp 31 u) (- u (expt 2 32)) u)))

(defun constant-value (instance expression)
  (let* ((insn (first expression))
         (arg (first (instruction-args insn))))
    (case (instruction-op insn)
      ((:i32.const :i64.const) arg)
      (:f32.const (make-wasm-float :f32 arg))
      (:f64.const (make-wasm-float :f64 arg))
      (:ref.null :null)
      (:ref.func (aref (ti-funcs instance) (idx-value arg)))
      (:global.get (global-value (aref (ti-globals instance) (idx-value arg))))
      (t (error "test engine: unsupported constant ~(~A~)" (instruction-op insn))))))

(defmethod engine-instantiate ((engine test-engine) module externs)
  (let ((instance (make-instance 'test-instance :engine engine :module module)))
    (loop for import in (module-imports module)
          for extern in externs
          do (vector-push-extend extern (space-of instance (import-kind import))))
    (dolist (func (module-funcs module))
      (vector-push-extend (make-instance 'test-func :instance instance
                                                    :index (length (ti-funcs instance))
                                                    :func func)
                          (ti-funcs instance)))
    (dolist (global (module-globals module))
      (vector-push-extend (make-instance 'test-global
                                         :val-type (global-val-type global)
                                         :mutable (global-mutable global)
                                         :value (constant-value instance (global-init global)))
                          (ti-globals instance)))
    (dolist (memory (module-memories module))
      (let ((limits (memory-limits memory)))
        (vector-push-extend (make-instance 'test-memory
                                           :octets (make-array (* (limits-min limits) +page+)
                                                               :element-type '(unsigned-byte 8)
                                                               :initial-element 0)
                                           :maximum (limits-max limits))
                            (ti-memories instance))))
    (dolist (table (module-tables module))
      (let ((limits (table-limits table)))
        (vector-push-extend (make-instance 'test-table
                                           :elements (make-array (limits-min limits)
                                                                 :initial-element :null)
                                           :maximum (limits-max limits)
                                           :ref-type (table-ref-type table))
                            (ti-tables instance))))
    (setf (ti-exports instance)
          (mapcar (lambda (export)
                    (cons (export-name export)
                          (aref (space-of instance (export-kind export))
                                (idx-value (export-index export)))))
                  (module-exports module)))
    (when (module-elems module)
      (error "test engine: element segments are not supported"))
    (dolist (data (module-datas module))
      (when (eq :active (data-mode data))
        (let* ((memory (aref (ti-memories instance) (idx-value (data-memory data))))
               (offset (u32 (constant-value instance (data-offset data))))
               (bytes (data-bytes data)))
          (when (> (+ offset (length bytes)) (length (tm-octets memory)))
            (error 'wasm-memory-out-of-bounds :instance instance :field data))
          (replace (tm-octets memory) bytes :start1 offset))))
    (let ((start (module-start module)))
      (when start
        (call-function (aref (ti-funcs instance) (idx-value (start-func start))) '())))
    instance))

;;; Execution

(defvar *depth* nil "Wasm frames of the running call; NIL outside a call.")
(defvar *max-depth* nil)
(defvar *fuel* nil "Fuel left in the running call; NIL for no bound.")

(defstruct tframe function locals (stack '()))

(defmethod call-function ((f test-func) args &key fuel max-depth on-start)
  (declare (ignore on-start))           ; no wasm-calls
  (if *depth*
      (run-function f args)
      (let* ((engine (instance-engine (tf-instance f)))
             (*depth* 0)
             (*max-depth* (or max-depth (engine-max-depth engine)))
             (*fuel* (or fuel (engine-fuel engine))))
        (run-function f args))))

(defun func-idx (f)
  (make-idx (tf-index f) :name (func-name (tf-func f))))

(defun zero-value (val-type)
  (case (val-type-key val-type)
    ((:i32 :i64) 0)
    (:f32 (make-wasm-float :f32 0))
    (:f64 (make-wasm-float :f64 0))
    (t :null)))

(defun run-function (f args)
  (let ((func (tf-func f))
        (*depth* (1+ *depth*)))
    (when (> *depth* *max-depth*)
      (error 'wasm-call-stack-exhausted :instance (tf-instance f) :field func
                                        :index (func-idx f)))
    (let ((frame (make-tframe
                  :function f
                  :locals (coerce (append args (mapcar (lambda (local) (zero-value (cdr local)))
                                                       (func-locals func)))
                                  'vector))))
      (run-instructions frame (func-body func) '(:body))
      (let ((n (length (type-use-results (func-type-use func)))))
        (reverse (subseq (tframe-stack frame) 0 n))))))

(defun run-instructions (frame instructions path)
  (loop for insn in instructions
        for i from 0
        do (run-instruction frame insn (append path (list i)))))

(defun trap (class frame insn path)
  (let ((f (tframe-function frame)))
    (error class :instance (tf-instance f) :field (tf-func f) :index (func-idx f)
                 :instruction insn :path path)))

(defun pop-value (frame)
  (pop (tframe-stack frame)))

(defun push-value (value frame)
  (push value (tframe-stack frame)))

(defun effective-address (frame insn path memory base width)
  (let ((address (+ (u32 base) (memarg-offset (first (instruction-args insn))))))
    (when (> (+ address width) (length (tm-octets memory)))
      (trap 'wasm-memory-out-of-bounds frame insn path))
    address))

(defun run-instruction (frame insn path)
  (when *fuel*
    (when (minusp (decf *fuel*))
      (trap 'wasm-fuel-exhausted frame insn path)))
  (let* ((op (instruction-op insn))
         (arg (first (instruction-args insn)))
         (instance (tf-instance (tframe-function frame)))
         (locals (tframe-locals frame)))
    (flet ((binary (function)
             (let* ((b (pop-value frame))
                    (a (pop-value frame)))
               (push-value (funcall function a b) frame))))
      (case op
        (:nop)
        (:unreachable (trap 'wasm-unreachable frame insn path))
        (:drop (pop-value frame))
        ((:i32.const :i64.const) (push-value arg frame))
        (:f32.const (push-value (make-wasm-float :f32 arg) frame))
        (:f64.const (push-value (make-wasm-float :f64 arg) frame))
        (:ref.null (push-value :null frame))
        (:ref.func (push-value (aref (ti-funcs instance) (idx-value arg)) frame))
        (:local.get (push-value (aref locals (idx-value arg)) frame))
        (:local.set (setf (aref locals (idx-value arg)) (pop-value frame)))
        (:local.tee (setf (aref locals (idx-value arg)) (first (tframe-stack frame))))
        (:global.get (push-value (global-value (aref (ti-globals instance) (idx-value arg))) frame))
        (:global.set (setf (tg-value (aref (ti-globals instance) (idx-value arg))) (pop-value frame)))
        (:i32.add (binary (lambda (a b) (s32 (+ a b)))))
        (:i32.sub (binary (lambda (a b) (s32 (- a b)))))
        (:i32.eqz (push-value (if (zerop (pop-value frame)) 1 0) frame))
        (:i32.div_s
         (binary (lambda (a b)
                   (cond ((zerop b) (trap 'wasm-integer-divide-by-zero frame insn path))
                         ((and (= a (- (expt 2 31))) (= b -1))
                          (trap 'wasm-integer-overflow frame insn path))
                         (t (truncate a b))))))
        (:i32.load
         (let* ((memory (aref (ti-memories instance) 0))
                (address (effective-address frame insn path memory (pop-value frame) 4)))
           (push-value (s32 (loop for k below 4
                                  sum (ash (aref (tm-octets memory) (+ address k)) (* 8 k))))
                       frame)))
        (:i32.store
         (let* ((value (pop-value frame))
                (memory (aref (ti-memories instance) 0))
                (address (effective-address frame insn path memory (pop-value frame) 4)))
           (loop for k below 4
                 do (setf (aref (tm-octets memory) (+ address k))
                          (ldb (byte 8 (* 8 k)) value)))))
        (:call
         (let* ((callee (aref (ti-funcs instance) (idx-value arg)))
                (n (length (func-type-params (extern-type callee))))
                (args (reverse (loop repeat n collect (pop-value frame)))))
           (dolist (result (call-function callee args))
             (push-value result frame))))
        (:if
         (if (zerop (pop-value frame))
             (run-instructions frame (instruction-else insn) (append path '(:else)))
             (run-instructions frame (instruction-body insn) path)))
        (t (error "test engine: unsupported instruction ~(~A~)" op))))))
