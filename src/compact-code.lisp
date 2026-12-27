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
  ((block-type :initarg :block-type :reader control-block-type)
   (args :initarg :args :reader control-args)
   (body :initform nil :reader control-body)
   (else :initform nil :reader control-else)
   (label :initform nil :reader control-label)))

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
            (if control (control-args control) payload)
            (and control (control-block-type control))
            (and control (control-body control))
            (and control (control-else control))
            (and control (control-label control))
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

;;; The checkers take an instruction, or in packed and foreign code its place.
;;; One place per active arm. The INSN- readers accept both: a method for places on
;;; the INSTRUCTION- readers would slow every interpreter that calls those (#78).

(defstruct (code-place (:constructor make-code-place (code)))
  code (position 0))

(defun place-values (place)
  (code-values (code-place-code place) (code-place-position place)))

(defun insn-op (insn)
  (if (code-place-p insn) (values (place-values insn)) (instruction-op insn)))

(defun insn-args (insn)
  (if (code-place-p insn) (nth-value 1 (place-values insn)) (instruction-args insn)))

(defun insn-block-type (insn)
  (if (code-place-p insn) (nth-value 2 (place-values insn)) (instruction-block-type insn)))

(defun insn-body (insn)
  (if (code-place-p insn) (nth-value 3 (place-values insn)) (instruction-body insn)))

(defun insn-else (insn)
  (if (code-place-p insn) (nth-value 4 (place-values insn)) (instruction-else insn)))

(defun insn-label (insn)
  (if (code-place-p insn) (nth-value 5 (place-values insn)) (instruction-label insn)))

(defun insn-comments (insn)
  "Values: the comments, trailing and else trailing comments of INSN. Decodes no
arguments: the writer asks for every instruction."
  (if (code-place-p insn)
      (let ((code (code-place-code insn)) (position (code-place-position insn)))
        (if (compact-arm-p code)
            (let ((extra (nth-value 3 (compact-position code position))))
              (when extra
                (values (compact-extra-comments extra) (compact-extra-trailing extra)
                        (compact-extra-else-trailing extra))))
            (values-list (nthcdr 6 (multiple-value-list (code-values code position))))))
      (values (node-comments insn) (node-trailing-comments insn)
              (instruction-else-trailing-comments insn))))

(defun ordinary-instruction (insn)
  "INSN, or a fresh instruction for a place: a place never leaves its walk."
  (if (code-place-p insn)
      (multiple-value-call #'expand-instruction (place-values insn))
      insn))

(defun walk-immediates (function code &key recursive)
  "Call FUNCTION on op, first two immediates (unnamed singleton indices
as integers for compact code) and the instruction: an ordinary one, or for other
code a CODE-PLACE that is moved on after the call. When RECURSIVE, descend in
preorder, then arm before else arm."
  (labels ((walk (arm)
             (cond ((listp arm) (walk-list arm))
                   ((compact-arm-p arm) (walk-packed arm))
                   (t (walk-foreign arm))))
           (walk-list (arm)
             (dolist (insn arm)
               (let ((args (instruction-args insn)))
                 (funcall function (instruction-op insn) (first args) (second args) insn))
               (when recursive
                 (walk (instruction-body insn))
                 (walk (instruction-else insn)))))
           (walk-packed (arm)
             (let ((place (make-code-place arm)))
               (dotimes (i (length (compact-arm-tags arm)))
                 (setf (code-place-position place) i)
                 (multiple-value-bind (op kind arg extra) (compact-position arm i)
                   (if (= kind 3)
                       (funcall function op (svref arg 0) (svref arg 1) place)
                       (funcall function op arg nil place))
                   (when (and recursive extra)
                     (walk (compact-extra-body extra))
                     (walk (compact-extra-else extra)))))))
           (walk-foreign (arm)
             (let ((place (make-code-place arm)))
               (dotimes (i (code-length arm))
                 (setf (code-place-position place) i)
                 (multiple-value-bind (op args use body else) (code-values arm i)
                   (declare (ignore use))
                   (funcall function op (first args) (second args) place)
                   (when recursive
                     (walk body)
                     (walk else)))))))
    (walk code)))

(defmethod func-code ((func func))
  (let ((body (slot-value func 'body)))
    (if (compact-arm-p body) body (func-body func))))

(defmethod func-body :around ((func func))
  (let ((body (call-next-method)))
    (if (compact-arm-p body) (expand-code body) body)))
