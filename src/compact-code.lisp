(in-package #:wasm-protocol)

;;; Code access. Positions count only the instructions directly in one arm.

(defgeneric func-code (func)
  (:documentation "The immutable code of FUNC, an ordinary instruction list or
an opaque sequence supporting CODE-LENGTH and CODE-VALUES."))

(defgeneric code-length (code)
  (:documentation "Number of direct positions in CODE, excluding nested arms."))

(defgeneric code-values (code position)
  (:documentation "At zero-based POSITION return the opcode, argument list,
block type, body code, else code, label, comments, trailing comments and else
trailing comments. Treat all values as immutable."))

(defun instruction-values (insn)
  (values (instruction-op insn) (instruction-args insn)
          (instruction-block-type insn) (instruction-body insn)
          (instruction-else insn) (instruction-label insn)
          (node-comments insn) (node-trailing-comments insn)
          (instruction-else-trailing-comments insn)))

(defmethod code-length ((code list))
  (length code))

(defmethod code-values ((code list) position)
  (instruction-values (nth position code)))

;;; Binary storage. Only control positions need children or labels. Their
;;; targets stay stable as the two vectors grow. Comments arrive separately.

(defstruct code-arm
  (ops (make-array 4 :adjustable t :fill-pointer 0))
  (payloads (make-array 4 :adjustable t :fill-pointer 0))
  annotations)

(defclass code-control ()
  ((block-type :initarg :block-type :reader instruction-block-type)
   (args :initarg :args :reader instruction-args)
   (body :initform nil :reader instruction-body)
   (else :initform nil :reader instruction-else)
   (label :initform nil :reader instruction-label)))

(defun arm-push (arm op payload)
  (vector-push-extend op (code-arm-ops arm))
  (vector-push-extend payload (code-arm-payloads arm)))

(defun set-arm-comments (arm position slot comments)
  (let ((table (or (code-arm-annotations arm)
                   (setf (code-arm-annotations arm) (make-hash-table)))))
    (setf (aref (or (gethash position table)
                    (setf (gethash position table) (vector nil nil nil)))
                slot)
          comments)))

(defmethod code-length ((code code-arm))
  (length (code-arm-ops code)))

(defun reader-position (code position)
  (let* ((op (aref (code-arm-ops code) position))
         (payload (aref (code-arm-payloads code) position))
         (control (and (typep payload 'code-control) payload))
         (table (code-arm-annotations code))
         (notes (and table (gethash position table))))
    (values op
            (if control (instruction-args control) payload)
            (and control (instruction-block-type control))
            (and control (instruction-body control))
            (and control (instruction-else control))
            (and control (instruction-label control))
            (and notes (aref notes 0))
            (and notes (aref notes 1))
            (and notes (aref notes 2)))))

;;; Immutable executable storage. The opcode IDs belong to this version
;;; only. Keep the reverse mapping in the existing instruction definitions.

(defparameter *compact-opcodes*
  (let ((ops (sort (loop for op being the hash-keys of *ops-by-keyword*
                         collect op)
                   #'string< :key #'symbol-name)))
    (assert (<= (length ops) #xfff))
    (loop for op in ops for id from 1
          do (setf (op-info-compact-id (op-info-of op)) id))
    (coerce (cons nil ops) 'simple-vector)))

(defun compact-opcodes ()
  "The shared read-only vector of opcode keywords. ID zero is reserved."
  *compact-opcodes*)

(defstruct (compact-arm (:constructor make-compact-arm (tags operands)))
  "An immutable sequence of direct instructions in one nonempty arm."
  (tags nil :type (simple-array (unsigned-byte 16) (*)) :read-only t)
  (operands nil :type simple-vector :read-only t))

(defstruct compact-extra
  (op nil :read-only t)
  (argument nil :read-only t)
  (type nil :read-only t)
  (nparams nil :read-only t)
  (nresults 0 :read-only t)
  (body nil :read-only t)
  (else nil :read-only t)
  (label nil :read-only t)
  (comments nil :read-only t)
  (trailing nil :read-only t)
  (else-trailing nil :read-only t))

(defun encode-operands (args)
  "Return the two-bit kind and payload. The reader supplies unboxed
scalars directly. List-valued arguments always retain their outer list."
  (cond ((null args) (values 0 nil))
        ((and (consp args) (cdr args)) (values 3 (coerce args 'simple-vector)))
        (t (let ((arg (if (consp args) (car args) args)))
             (if (and (typep arg 'idx) (null (idx-name arg)) (integerp (idx-value arg)))
                 (values 2 (idx-value arg))
                 (values 1 arg))))))

(defun pack-code (code)
  "Pack list or foreign code recursively into immutable arrays. Return NIL
for empty code and reuse existing compact arms, including nested arms."
  (when (compact-arm-p code) (return-from pack-code code))
  (let ((n (code-length code)))
    (when (plusp n)
      (let ((tags (make-array n :element-type '(unsigned-byte 16)))
            (operands (make-array n))
            (i 0))
        (flet ((emit (op args use body else label comments trailing else-trailing)
                 (let* ((info (op-info-of op))
                        (id (if info (op-info-compact-id info) 0)))
                   (multiple-value-bind (kind arg) (encode-operands args)
                     (let ((extra
                             (when (or (zerop id) (member op '(:block :loop :if :try_table))
                                       use body else label comments trailing else-trailing)
                               (make-compact-extra
                                :op op :argument arg :type use
                                :nparams (unless (and use (type-use-index use))
                                           (if use (length (type-use-params use)) 0))
                                :nresults (if use (length (type-use-results use)) 0)
                                :body (pack-code body) :else (pack-code else)
                                :label label :comments comments :trailing trailing
                                :else-trailing else-trailing))))
                       (setf (aref tags i) (logior id (ash kind 12) (if extra #x4000 0))
                             (svref operands i) (or extra arg)))))
                 (incf i)))
          (typecase code
            (list (dolist (insn code)
                    (multiple-value-call #'emit (instruction-values insn))))
            (code-arm (dotimes (p n)
                        (multiple-value-call #'emit (reader-position code p))
                        (setf (aref (code-arm-payloads code) p) nil)))
            (t (dotimes (p n)
                 (multiple-value-call #'emit (code-values code p))))))
        (make-compact-arm tags operands)))))

(defmethod code-length ((code compact-arm))
  (length (compact-arm-tags code)))

(declaim (inline compact-position))
(defun compact-position (code position)
  "Read OP, argument kind, raw argument and optional metadata without consing."
  (let* ((tag (aref (compact-arm-tags code) position))
         (operand (svref (compact-arm-operands code) position))
         (extra (and (logbitp 14 tag) operand)))
    (values (if extra (compact-extra-op extra)
                (svref *compact-opcodes* (logand tag #xfff)))
            (ldb (byte 2 12) tag)
            (if extra (compact-extra-argument extra) operand)
            extra)))

(defun decode-operands (kind arg)
  (ecase kind
    (0 nil)
    (1 (list arg))
    (2 (list (make-idx arg)))
    (3 (coerce arg 'list))))

(defmethod code-values ((code compact-arm) position)
  (multiple-value-bind (op kind arg extra) (compact-position code position)
    (values op (decode-operands kind arg)
            (and extra (compact-extra-type extra))
            (and extra (compact-extra-body extra))
            (and extra (compact-extra-else extra))
            (and extra (compact-extra-label extra))
            (and extra (compact-extra-comments extra))
            (and extra (compact-extra-trailing extra))
            (and extra (compact-extra-else-trailing extra)))))

;;; Explicit tree access and diagnostic snapshots. Never memoize expansions.

(defun expand-code (code)
  (if (listp code)
      code
      (loop for i below (code-length code)
            collect (multiple-value-call #'expand-instruction (code-values code i)))))

(defun expand-instruction (op args block-type body else label comments trailing else-trailing)
  (make-instance 'instruction :op op :args args :block-type block-type
                              :body (expand-code body) :else (expand-code else)
                              :label label :comments comments :trailing-comments trailing
                              :else-trailing-comments else-trailing))

;;; The existing checkers read one instruction at a time. Each active
;;; opaque arm owns its cursor, so recursion cannot overwrite the parent.

(defclass code-cursor ()
  ((op :reader instruction-op)
   (args :reader instruction-args)
   (block-type :reader instruction-block-type)
   (body :reader instruction-body)
   (else :reader instruction-else)
   (label :reader instruction-label)
   (comments :reader node-comments)
   (trailing :reader node-trailing-comments)
   (else-trailing :reader instruction-else-trailing-comments)))

;; Specializing on the cursor lets CLOS resolve its slot locations once
;; per sequence. Each recursive arm gets a distinct cursor.
(defmethod visit-compact-arm ((cursor code-cursor) function code)
  (dotimes (i (code-length code))
    (multiple-value-bind (op args use body else label comments trailing else-trailing)
        (code-values code i)
      (setf (slot-value cursor 'op) op
            (slot-value cursor 'args) args
            (slot-value cursor 'block-type) use
            (slot-value cursor 'body) body
            (slot-value cursor 'else) else
            (slot-value cursor 'label) label
            (slot-value cursor 'comments) comments
            (slot-value cursor 'trailing) trailing
            (slot-value cursor 'else-trailing) else-trailing)
      (funcall function cursor))))

(defun walk-code (function code)
  "Visit each direct instruction in order. FUNCTION must not retain its argument."
  (when code
    (if (listp code)
        (mapc function code)
        (visit-compact-arm (make-instance 'code-cursor) function code))))

;;; Validation reads the two common immediates directly. For the rules
;;; that need a list or a block, this position implements just the readers
;;; they use. There is only one such location per active arm.

(defstruct (compact-location (:constructor make-compact-location (code)))
  code (position 0))

(defun location-values (location)
  (compact-position (compact-location-code location)
                    (compact-location-position location)))

(defmethod instruction-op ((insn compact-location))
  (values (location-values insn)))

(defmethod instruction-args ((insn compact-location))
  (multiple-value-bind (op kind arg) (location-values insn)
    (declare (ignore op))
    (decode-operands kind arg)))

(defmethod instruction-block-type ((insn compact-location))
  (compact-extra-type (nth-value 3 (location-values insn))))

(defmethod instruction-body ((insn compact-location))
  (compact-extra-body (nth-value 3 (location-values insn))))

(defmethod instruction-else ((insn compact-location))
  (compact-extra-else (nth-value 3 (location-values insn))))

(defun walk-immediates (function code &key recursive)
  "Call FUNCTION on op, first two immediates (unnamed singleton indices
as integers for compact code) and a temporary instruction location.
When RECURSIVE, descend in preorder, then arm before else arm."
  (labels ((walk (arm)
             (when arm
               (if (compact-arm-p arm)
                   (let ((location (make-compact-location arm)))
                     (dotimes (i (length (compact-arm-tags arm)))
                       (setf (compact-location-position location) i)
                       (multiple-value-bind (op kind arg extra) (compact-position arm i)
                         (if (= kind 3)
                             (funcall function op (svref arg 0) (svref arg 1) location)
                             (funcall function op arg nil location))
                         (when (and recursive extra)
                           (walk (compact-extra-body extra))
                           (walk (compact-extra-else extra))))))
                   (walk-code #'visit arm))))
           (visit (insn)
             (let ((args (instruction-args insn)))
               (funcall function (instruction-op insn) (first args) (second args) insn))
             (when recursive
               (walk (instruction-body insn))
               (walk (instruction-else insn)))))
    (walk code)))

(defmethod func-code ((func func))
  (let ((body (slot-value func 'body)))
    (if (compact-arm-p body) body (func-body func))))

(defmethod func-body :around ((func func))
  (let ((body (call-next-method)))
    (if (compact-arm-p body) (expand-code body) body)))
