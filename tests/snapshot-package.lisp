(defpackage #:wasm-protocol/snapshot-tests
  (:use #:cl #:rove #:wasm-protocol)
  (:import-from #:wasm-protocol/engine-tests #:test-engine #:test-instance))

(in-package #:wasm-protocol/snapshot-tests)

;;; Slice 6 (wasm-backend-lisp#3): helpers for the snapshot tests. Public
;;; interface only. SNAP-ENGINE is the slice-4 test engine given :snapshot, a
;;; settable list of running calls, and active element segments; the test
;;; instance gets a SEGMENT-DROPPED-P method over a settable dropped set.

(defun w (string)
  "WAT text from STRING, each backquote turned into a double quote."
  (substitute #\" #\` string))

(defun module-of (text)
  (read-wat (w text)))

(defun starts-with (prefix string)
  (and (stringp string)
       (<= (length prefix) (length string))
       (string= prefix string :end2 (length prefix))))

(defun condition-of (thunk)
  "The ERROR THUNK signals, or NIL."
  (handler-case (progn (funcall thunk) nil)
    (error (c) c)))

(defmacro caught (form)
  `(condition-of (lambda () ,form)))

(defun not-supported-p (condition operation capability)
  (and (typep condition 'wasm-not-supported)
       (eq operation (wasm-not-supported-operation condition))
       (eq capability (wasm-not-supported-capability condition))))

(defun host (params results function)
  (make-host-function (list params results) function))

;;; The engine

(defclass snap-engine (test-engine)
  ((running :initarg :running :initform '() :accessor snap-engine-running))
  (:default-initargs :capabilities '(:fuel :snapshot)))

(defmethod engine-calls ((engine snap-engine))
  (snap-engine-running engine))

(defclass snap-call (wasm-call) ()
  (:documentation "A running call, as engine-calls reports it."))

(defun engine (&rest initargs)
  "A fresh snap engine; :capabilities defaults to (:fuel :snapshot)."
  (apply #'make-instance 'snap-engine initargs))

(defun item-value (instance expression)
  (let ((insn (first expression)))
    (ecase (instruction-op insn)
      (:ref.func (instance-extern instance :func (idx-value (first (instruction-args insn)))))
      (:ref.null :null))))

(defmethod engine-instantiate ((engine snap-engine) module externs)
  "The test engine's instantiation without element segments, then the active
ones written into their tables; the instance keeps MODULE."
  (let* ((stripped (make-instance 'wasm-module
                                  :name (module-name module)
                                  :fields (remove-if (lambda (field) (typep field 'element-segment))
                                                     (module-fields module))))
         (instance (call-next-method engine stripped externs)))
    (reinitialize-instance instance :module module)
    (dolist (elem (module-elems module))
      (when (eq :active (elem-mode elem))
        (let ((table (instance-extern instance :table (idx-value (elem-table elem))))
              (offset (ldb (byte 32 0) (first (instruction-args (first (elem-offset elem)))))))
          (loop for item in (elem-items elem)
                for k from offset
                do (setf (table-ref table k) (item-value instance item))))))
    instance))

(defun inst (text &key (engine (engine)) imports)
  (instantiate engine (module-of text) :imports imports))

;;; Dropped segments: by default the active data segments and the active and
;;; declarative element segments of the instance's module (applied at
;;; instantiation); SETF DROPPED-SEGMENTS replaces the set.

(defvar *dropped* (make-hash-table :test 'eq))

(defun default-dropped (instance)
  (let ((module (instance-module instance)))
    (append (loop for data in (module-datas module)
                  for i from 0
                  when (eq :active (data-mode data)) collect (list :data i))
            (loop for elem in (module-elems module)
                  for i from 0
                  unless (eq :passive (elem-mode elem)) collect (list :elem i)))))

(defun dropped-segments (instance)
  (multiple-value-bind (set found) (gethash instance *dropped*)
    (if found set (default-dropped instance))))

(defun (setf dropped-segments) (set instance)
  (setf (gethash instance *dropped*) set))

(defmethod segment-dropped-p ((instance test-instance) kind index)
  (and (member (list kind index) (dropped-segments instance) :test #'equal) t))

;;; Externs that count their state reads (imports must not be read)

(defvar *reads* 0)

(defclass counted-memory (memory-extern) ())
(defmethod extern-type ((m counted-memory))
  (make-instance 'memory :limits (make-instance 'limits :minimum 1)))
(defmethod memory-size ((m counted-memory))
  (incf *reads*)
  1)
(defmethod memory-read ((m counted-memory) address length)
  (incf *reads*)
  (make-array length :element-type '(unsigned-byte 8) :initial-element 7))

(defclass counted-global (global-extern) ())
(defmethod extern-type ((g counted-global))
  (make-instance 'global :val-type (make-val-type :i32) :mutable t))
(defmethod global-value ((g counted-global))
  (incf *reads*)
  3)

(defclass counted-table (table-extern) ())
(defmethod extern-type ((tb counted-table))
  (make-instance 'table :limits (make-instance 'limits :minimum 2)
                        :ref-type (make-val-type :funcref)))
(defmethod table-size ((tb counted-table))
  (incf *reads*)
  2)
(defmethod table-ref ((tb counted-table) index)
  (incf *reads*)
  :null)

;;; A sparse memory past 2^31 octets, in a hand-built instance

(defclass sparse-memory (memory-extern)
  ((pages :initarg :pages :reader sparse-pages)
   (octets :initform (make-hash-table) :reader sparse-octets)))

(defmethod extern-type ((m sparse-memory))
  (make-instance 'memory :limits (make-instance 'limits :minimum (sparse-pages m))))

(defmethod memory-size ((m sparse-memory))
  (sparse-pages m))

(defmethod memory-read ((m sparse-memory) address length)
  (let ((octets (make-array length :element-type '(unsigned-byte 8) :initial-element 0)))
    (maphash (lambda (at octet)
               (when (and (<= address at) (< at (+ address length)))
                 (setf (aref octets (- at address)) octet)))
             (sparse-octets m))
    octets))

(defmethod memory-write ((m sparse-memory) address octets)
  (loop for octet across octets
        for at from address
        do (if (zerop octet)
               (remhash at (sparse-octets m))
               (setf (gethash at (sparse-octets m)) octet)))
  octets)

(defclass sparse-instance (wasm-instance)
  ((memory :initarg :memory :reader sparse-instance-memory)))

(defmethod instance-extern ((instance sparse-instance) kind index)
  (when (and (eq kind :memory) (eql index 0))
    (sparse-instance-memory instance)))

(defmethod segment-dropped-p ((instance sparse-instance) kind index)
  nil)

(defun sparse-instance (pages)
  "An instance of (module (memory PAGES)) whose memory stores only non-zero octets."
  (make-instance 'sparse-instance
                 :engine (engine)
                 :module (module-of (format nil "(module (memory ~D))" pages))
                 :memory (make-instance 'sparse-memory :pages pages)))

;;; Reading results

(defun insn-form (insn)
  "(op . args) of INSN, an idx as (:idx value name)."
  (cons (instruction-op insn)
        (mapcar (lambda (arg)
                  (if (typep arg 'idx) (list :idx (idx-value arg) (idx-name arg)) arg))
                (instruction-args insn))))

(defun expr-form (expression)
  (mapcar #'insn-form expression))

(defun init-form (global)
  (expr-form (global-init global)))

(defun generated-datas (module)
  "The active data segments of a snapshot (the generated ones) as
(memory-index offset-form octet-list)."
  (loop for data in (module-datas module)
        when (eq :active (data-mode data))
          collect (list (idx-value (data-memory data))
                        (expr-form (data-offset data))
                        (coerce (data-bytes data) 'list))))

(defun generated-elems (module)
  "The active element segments of a snapshot as (table-index offset-form item-forms)."
  (loop for elem in (module-elems module)
        when (eq :active (elem-mode elem))
          collect (list (idx-value (elem-table elem))
                        (expr-form (elem-offset elem))
                        (mapcar #'expr-form (elem-items elem)))))

(defun write-octets (instance address &rest octets)
  (memory-write (instance-extern instance :memory 0) address
                (coerce octets '(simple-array (unsigned-byte 8) (*)))))

(defun func-position (instance extern)
  "EXTERN's index in INSTANCE's function space, :null for null, or NIL."
  (if (eq extern :null)
      :null
      (loop for k from 0
            for f = (instance-extern instance :func k)
            while f
            when (eq f extern) return k)))
