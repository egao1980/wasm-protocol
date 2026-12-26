(in-package #:wasm-protocol)

;;; Slice 6 (wasm-backend-lisp#3): save an idle instance as a standard module.
;;; The protocol builds the module from the public engine interface; the engine
;;; adds only SEGMENT-DROPPED-P and the :snapshot capability.

;;; Conditions

(define-condition wasm-snapshot-error (wasm-error)
  ((instance :initarg :instance :initform nil :reader wasm-snapshot-error-instance)
   (message :initarg :message :initform "cannot save the instance"
            :reader wasm-snapshot-error-message))
  (:report (lambda (c s) (write-string (wasm-snapshot-error-message c) s)))
  (:documentation "SNAPSHOT-INSTANCE could not save INSTANCE; MESSAGE says why."))

(define-condition wasm-call-running (wasm-snapshot-error)
  ((calls :initarg :calls :initform '() :reader wasm-call-running-calls))
  (:default-initargs :message "cannot save an instance while a call runs")
  (:documentation "A call runs (or is stopped) on the instance's engine: CALLS, the
engine's running calls. Abort or finish them, then save."))

(define-condition wasm-snapshot-value-error (wasm-snapshot-error)
  ((extern :initarg :extern :initform nil :reader wasm-snapshot-value-error-extern)
   (index :initarg :index :initform nil :reader wasm-snapshot-value-error-index)
   (value :initarg :value :initform nil :reader wasm-snapshot-value-error-value))
  (:default-initargs :message "no constant form for a value")
  (:documentation "VALUE, held by EXTERN (a global-extern, or a table-extern at
element INDEX; INDEX NIL for a global), has no constant form: a non-null externref
or a function outside the instance's function space. Restart USE-NULL writes
ref.null there and the snapshot goes on."))

(defun use-null (&optional condition)
  "Invoke the USE-NULL restart for CONDITION: ref.null in place of a value with no
constant form (a table element is skipped, as null). Signals control-error when no
such restart is active."
  (invoke-stop-restart 'use-null condition))

;;; Generics

(defgeneric segment-dropped-p (instance kind index)
  (:documentation "Engine (:snapshot): true when INSTANCE's segment INDEX of KIND
(:data or :elem) is dropped: data.drop / elem.drop ran, or an active segment was
applied at instantiation or by redefine-fields. No default method."))

(defgeneric snapshot-instance (instance)
  (:documentation "A new wasm-module holding INSTANCE's current state: its module's
fields (start dropped, mutable globals, memory and table sizes, segment modes
updated), then active data and element segments for memory and table contents.
Checks :snapshot (wasm-not-supported), then that no call runs on the engine
(wasm-call-running). Values with no constant form signal
wasm-snapshot-value-error (restart use-null). INSTANCE and its module are not
modified. The default method signals wasm-not-supported.")
  (:method (instance)
    (declare (ignore instance))
    (reserved-not-supported 'snapshot-instance))
  (:method ((instance wasm-instance))
    (let ((engine (instance-engine instance)))
      (require-capability engine :snapshot 'snapshot-instance)
      (let ((calls (engine-calls engine)))
        (when calls
          (error 'wasm-call-running :instance instance :calls calls)))
      (build-snapshot instance))))

;;; Helpers

(defconstant +snapshot-chunk+ (* 16 65536)
  "Octets per memory-read while scanning a memory.")

(defconstant +snapshot-zero-run+ 16
  "This many zero octets or more end a generated data segment.")

(defun copy-node (node &rest initargs)
  "A fresh node of NODE's class with its slots, INITARGS overriding. NODE is not
changed."
  (apply #'make-instance (class-of node)
         (append initargs
                 (loop for slot in (node-slots node)
                       collect (intern (symbol-name slot) :keyword)
                       collect (slot-value node slot)))))

(defun const-insn (op arg)
  (make-instance 'instruction :op op :args (list arg)))

(defun imports-of-kind (module kind)
  (count kind (module-imports module) :key #'import-kind))

(defstruct (func-space (:constructor make-func-space (instance)))
  instance
  (map nil)
  (names nil)
  (type-idxs (make-hash-table :test 'eq))
  (seen (make-hash-table :test 'eq)))

(defun func-space-ensure (space)
  "Fill SPACE: extern -> first index in the instance's function space, and names."
  (unless (func-space-map space)
    (let* ((instance (func-space-instance space))
           (module (instance-module instance))
           (names (coerce (append (loop for import in (module-imports module)
                                        when (eq :func (import-kind import))
                                          collect (let ((desc (import-desc import)))
                                                    (and (typep desc 'func) (func-name desc))))
                                  (mapcar #'func-name (module-funcs module)))
                          'simple-vector))
           (map (make-hash-table :test 'eq)))
      (dotimes (k (length names))
        (let ((extern (instance-extern instance :func k)))
          (when (and extern (not (gethash extern map)))
            (setf (gethash extern map) k))))
      (setf (func-space-names space) names
            (func-space-map space) map)))
  space)

(defun space-type-idx (space def gc-value)
  "The idx (by $name) of GC-VALUE's type definition DEF in the types of SPACE's
module, or NIL: DEF itself, else the same canonical type (a struct or array made
by another module, #42)."
  (let ((idxs (func-space-type-idxs space)))
    (multiple-value-bind (idx known) (gethash def idxs)
      (if known
          idx
          (setf (gethash def idxs)
                (let* ((module (instance-module (func-space-instance space)))
                       (types (module-types module))
                       (k (or (position def types)
                              (let ((id (value-type-identity gc-value)))
                                (and id (position id (context-identities module)
                                                  :end (length types)))))))
                  (and k (make-idx k :name (type-def-name (nth k types))))))))))

(defun constant-step (value type space)
  "Values: the instructions (a list) that finish VALUE of TYPE, a val-type or a
packed storage type, and the (value . type) parts to write before them. NIL when
VALUE has no constant form."
  (etypecase type
    (keyword (list (const-insn :i32.const (wasm-signed value 32))))
    (num-type
     (let* ((kind (num-type-kind type))
            (v (to-wasm-value value type)))
       (list (ecase kind
               (:i32 (const-insn :i32.const (wasm-signed v 32)))
               (:i64 (const-insn :i64.const (wasm-signed v 64)))
               (:f32 (const-insn :f32.const (wasm-float-bits v)))
               (:f64 (const-insn :f64.const (wasm-float-bits v)))
               (:v128 (const-insn :v128.const v))))))
    (ref-type
     (let ((heap (ref-type-heap-type type)))
       (cond ((eq value :null) (list (const-insn :ref.null heap)))
             ((and (not (eq heap :extern)) (typep value 'function-extern))
              (func-space-ensure space)
              (let ((k (gethash value (func-space-map space))))
                (and k (list (const-insn :ref.func
                                         (make-idx k :name (svref (func-space-names space) k)))))))
             ((typep value '(or i31 gc-struct gc-array))
              (multiple-value-bind (own parts) (gc-value-step value space)
                (values (if (and own (eq heap :extern))
                            (append own (list (make-instance 'instruction :op :extern.convert_any)))
                            own)
                        parts)))
             (t nil))))))

(defun space-value-constant (value val-type space)
  "The constant instructions (a list) for VALUE of VAL-TYPE, or NIL when it has
none. A GC struct or array becomes struct.new / array.new_fixed over its fields;
one reached twice (shared, or a cycle) has no constant form. The nesting of GC
objects costs no control stack (#70): WORK holds the instructions and the
(value . type) parts still to write, in order."
  (let ((insns '())
        (work (list (cons value val-type))))
    (loop while work
          do (let ((item (pop work)))
               (if (consp item)
                   (multiple-value-bind (own parts) (constant-step (car item) (cdr item) space)
                     (unless own (return-from space-value-constant nil))
                     (setf work (append parts own work)))
                   (push item insns))))
    (nreverse insns)))

(defun gc-value-step (value space)
  "CONSTANT-STEP of the i31, struct or array VALUE. NIL when its module lacks the
type. NIL also for a struct or array reachable twice from the values being saved:
a constant would build two copies where the instance has one object, so EQ-ness
would be lost; the caller signals WASM-SNAPSHOT-VALUE-ERROR, and USE-NULL saves
ref.null instead."
  (flet ((op (op &rest args) (list (make-instance 'instruction :op op :args args)))
         (first-visit-p ()
           (let ((seen (func-space-seen space)))
             (and (not (gethash value seen))
                  (setf (gethash value seen) t)))))
    (cond ((typep value 'i31)
           (values (op :ref.i31)
                   (list (cons (i31-value value) :i32))))
          ((not (first-visit-p)) nil)
          ((typep value 'gc-struct)
           (let* ((def (gc-struct-type value))
                  (idx (space-type-idx space def value)))
             (and idx
                  (values (op :struct.new idx)
                          (loop for field in (struct-type-fields (type-def-type def))
                                for i from 0
                                collect (cons (gc-struct-field value i)
                                              (field-type-storage field)))))))
          (t
           (let* ((def (gc-array-type value))
                  (idx (space-type-idx space def value))
                  (storage (field-type-storage (array-type-field (type-def-type def))))
                  (n (gc-array-length value)))
             (and idx
                  (values (op :array.new_fixed idx n)
                          (loop for i below n
                                collect (cons (gc-array-element value i) storage)))))))))

(defun value-constant (value val-type instance)
  "The constant instructions (a list) that build VALUE, a wasm value of VAL-TYPE as
INVOKE gives it, in INSTANCE: i32.const ... v128.const, ref.null, ref.func of a
function in INSTANCE's function space (by its $name), ref.i31, struct.new and
array.new_fixed over a tree of GC objects whose types INSTANCE's module has, and
extern.convert_any of one as an externref. NIL when VALUE has no constant form:
a host externref or anyref, an exnref, a function not in INSTANCE, a GC object
reached twice (shared or cyclic: a constant would build copies, losing EQ), or one
whose type the module lacks. Print the list with WRITE-WAT and :MODULE."
  (space-value-constant value val-type (make-func-space instance)))

(defun resolve-value (instance extern index value val-type space where)
  "VALUE's constant instructions (a list); else signal wasm-snapshot-value-error.
NIL when USE-NULL was taken."
  (or (space-value-constant value val-type space)
      (restart-case
          (error 'wasm-snapshot-value-error
                 :instance instance :extern extern :index index :value value
                 :message (format nil "no constant form for a value: ~A" where))
        (use-null ()
          :report "Use ref.null for this value."
          nil))))

(defun next-nonzero (chunk start)
  "Index of the first non-zero octet of CHUNK at or after START, or NIL."
  (declare (type (simple-array (unsigned-byte 8) (*)) chunk)
           (type fixnum start)
           (optimize speed))
  (loop for i of-type fixnum from start below (length chunk)
        unless (zerop (aref chunk i)) return i))

(defun memory-stretches (memory octets)
  "(start . last) of each stretch of MEMORY's first OCTETS octets that starts and
ends non-zero and holds no run of +snapshot-zero-run+ zeros, in address order.
Reads in bounded chunks."
  (let ((start nil) (last 0) (stretches '()))
    (loop for base from 0 below octets by +snapshot-chunk+
          do (let ((chunk (memory-read memory base (min +snapshot-chunk+ (- octets base)))))
               (unless (typep chunk '(simple-array (unsigned-byte 8) (*)))
                 (setf chunk (coerce chunk '(simple-array (unsigned-byte 8) (*)))))
               (loop for p = (next-nonzero chunk 0) then (next-nonzero chunk (1+ p))
                     while p
                     do (let ((a (+ base p)))
                          (cond ((null start) (setf start a))
                                ((>= (- a last 1) +snapshot-zero-run+)
                                 (push (cons start last) stretches)
                                 (setf start a)))
                          (setf last a)))))
    (when start (push (cons start last) stretches))
    (nreverse stretches)))

(defun offset-insn (address-type n)
  "The constant offset N of a segment of a memory or table of ADDRESS-TYPE."
  (if (eq address-type :i64)
      (const-insn :i64.const (wasm-signed n 64))
      (const-insn :i32.const (wasm-signed n 32))))

(defun memory-data-segments (memory index octets address-type)
  (loop for (start . last) in (memory-stretches memory octets)
        collect (make-instance 'data-segment
                               :mode :active
                               :memory (make-idx index)
                               :offset (list (offset-insn address-type start))
                               :bytes (coerce (memory-read memory start (1+ (- last start)))
                                              '(simple-array (unsigned-byte 8) (*))))))

(defun table-element-segments (instance table node index space)
  "Active element segments for the runs of non-null elements of TABLE."
  (let ((type (table-ref-type node)) (segments '()) (run-start nil) (items '()))
    (flet ((close-run ()
             (when items
               (push (make-instance 'element-segment
                                    :mode :active
                                    :table (make-idx index)
                                    :offset (list (offset-insn (limits-address-type (table-limits node)) run-start))
                                    :ref-type type
                                    :items (nreverse items))
                     segments))
             (setf run-start nil items '())))
      (dotimes (e (table-size table))
        (let* ((value (table-ref table e))
               (insn (and (not (eq value :null))
                          (resolve-value instance table e value type space
                                         (format nil "table ~D element ~D" index e)))))
          (cond (insn
                 (unless run-start (setf run-start e))
                 (push insn items))
                (t (close-run)))))
      (close-run))
    (nreverse segments)))

(defun build-snapshot (instance)
  "The module of SNAPSHOT-INSTANCE, after its checks."
  (let* ((module (instance-module instance))
         (space (make-func-space instance))
         (global-k (imports-of-kind module :global))
         (memory-k (imports-of-kind module :memory))
         (table-k (imports-of-kind module :table))
         (data-i 0)
         (elem-i 0)
         (memories '())
         (tables '())
         (fields '()))
    (dolist (field (module-fields module))
      (typecase field
        (start)
        (global
         (push (if (global-mutable field)
                   (let* ((extern (instance-extern instance :global global-k))
                          (type (global-val-type field))
                          (insns (or (resolve-value instance extern nil (global-value extern) type space
                                                    (format nil "global ~D" global-k))
                                     (list (const-insn :ref.null (ref-type-heap-type type))))))
                     (copy-node field :init insns))
                   field)
               fields)
         (incf global-k))
        (memory
         (let ((extern (instance-extern instance :memory memory-k)))
           (push (list memory-k extern (memory-size extern)
                       (limits-address-type (memory-limits field)))
                 memories)
           (push (copy-node field :limits (copy-node (memory-limits field)
                                                     :minimum (memory-size extern)))
                 fields))
         (incf memory-k))
        (table
         (let ((extern (instance-extern instance :table table-k)))
           (push (list table-k extern field) tables)
           ;; The generated segments hold every non-null element, so the
           ;; default of a nullable type is null: an init would come back in
           ;; the elements that are null now (#69).
           (push (copy-node field
                            :limits (copy-node (table-limits field) :minimum (table-size extern))
                            :init (if (ref-type-nullable (table-ref-type field))
                                      nil
                                      (table-init field)))
                 fields))
         (incf table-k))
        (data-segment
         (push (copy-node field :mode :passive :memory nil :offset nil
                                :bytes (if (segment-dropped-p instance :data data-i)
                                           (make-array 0 :element-type '(unsigned-byte 8))
                                           (data-bytes field)))
               fields)
         (incf data-i))
        (element-segment
         (push (copy-node field :mode (if (segment-dropped-p instance :elem elem-i)
                                          :declarative
                                          :passive)
                                :table nil :offset nil)
               fields)
         (incf elem-i))
        (t (push field fields))))
    (let ((elems (loop for (index extern node) in (reverse tables)
                       append (table-element-segments instance extern node index space)))
          (datas (loop for (index extern pages address-type) in (reverse memories)
                                 append (memory-data-segments extern index (* pages 65536) address-type))))
      (copy-node module :fields (append (nreverse fields) datas elems)))))
