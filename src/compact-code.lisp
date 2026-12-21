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
  memory-zero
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

(defun arm-args (code op payload)
  ;; Compound arguments keep their original shape. Scalar arguments occupy
  ;; one cell. The common memory-zero case packs the six alignment bits
  ;; below the offset, sharing the memory reference across loads and stores.
  (cond ((listp payload) payload)
        ((and (integerp payload) (eq :memarg (op-info-imm (op-info-of op))))
         (list (make-instance 'memarg :offset (ash payload -6)
                                      :align (ash 1 (ldb (byte 6 0) payload))
                                      :memory (code-arm-memory-zero code))))
        (t (list payload))))

(defmethod code-values ((code code-arm) position)
  (let* ((op (aref (code-arm-ops code) position))
         (payload (aref (code-arm-payloads code) position))
         (control (and (typep payload 'code-control) payload))
         (table (code-arm-annotations code))
         (notes (and table (gethash position table))))
    (values op
            (if control (instruction-args control) (arm-args code op payload))
            (and control (instruction-block-type control))
            (and control (instruction-body control))
            (and control (instruction-else control))
            (and control (instruction-label control))
            (and notes (aref notes 0))
            (and notes (aref notes 1))
            (and notes (aref notes 2)))))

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

(defmethod func-code ((func func))
  (let ((body (slot-value func 'body)))
    (if (code-arm-p body) body (func-body func))))

(defmethod func-body :around ((func func))
  (let ((body (call-next-method)))
    (if (code-arm-p body) (expand-code body) body)))
