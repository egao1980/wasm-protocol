(in-package #:wasm-protocol)

(define-condition wasm-error (error) ()
  (:documentation "Root of every error signalled by wasm-protocol."))

(define-condition wat-syntax-error (wasm-error)
  ((line :initarg :line :initform nil :reader wat-syntax-error-line)
   (column :initarg :column :initform nil :reader wat-syntax-error-column)
   (message :initarg :message :initform "malformed text"
            :reader wat-syntax-error-message))
  (:report (lambda (c s)
             (format s "WAT syntax error~@[ at line ~A~]~@[, column ~A~]: ~A"
                     (wat-syntax-error-line c) (wat-syntax-error-column c)
                     (wat-syntax-error-message c))))
  (:documentation "Malformed WebAssembly text. LINE and COLUMN count from 1 at the
offending token."))

(define-condition wat-reader-error (reader-error wat-syntax-error) ()
  (:report (lambda (c s)
             (format s "WAT syntax error in #w~@[ at line ~A~]~@[, column ~A~]: ~A"
                     (wat-syntax-error-line c) (wat-syntax-error-column c)
                     (wat-syntax-error-message c))))
  (:documentation "Malformed WAT read by the #w reader macro (WAT-READTABLE). LINE and
COLUMN count from 1 at the ( after #w. :STREAM is the stream being read."))

(define-condition wat-unknown-identifier (wat-syntax-error)
  ((name :initarg :name :initform nil :reader wat-unknown-identifier-name)
   (space :initarg :space :initform nil :reader wat-unknown-identifier-space))
  (:documentation "An $id that names nothing in its index space. The USE-VALUE
restart resolves it to an integer index; the reference takes the name of the entry at that index, or none, so printed text reads back."))

(defun skip-field (&optional condition)
  "Invoke the SKIP-FIELD restart for CONDITION: drop the module field being read
and go on with the next one. Returns NIL when no such restart is active."
  (let ((restart (find-restart 'skip-field condition)))
    (when restart (invoke-restart restart))))

(define-condition wasm-binary-error (wasm-error)
  ((offset :initarg :offset :initform 0 :reader wasm-binary-error-offset)
   (message :initarg :message :initform "malformed binary"
            :reader wasm-binary-error-message))
  (:report (lambda (c s)
             (format s "WebAssembly binary error at offset ~D: ~A"
                     (wasm-binary-error-offset c) (wasm-binary-error-message c))))
  (:documentation "Malformed WebAssembly binary. OFFSET is the octet offset in the
input where the offending item starts."))

(define-condition wasm-custom-section-error (wasm-binary-error)
  ((name :initarg :name :initform nil :reader wasm-custom-section-error-name))
  (:report (lambda (c s)
             (format s "Malformed ~S custom section at offset ~D: ~A"
                     (wasm-custom-section-error-name c)
                     (wasm-binary-error-offset c) (wasm-binary-error-message c))))
  (:documentation "A malformed name or comments custom section. The SKIP-SECTION
restart keeps it as a plain custom-section field."))

(define-condition wasm-encode-error (wasm-error)
  ((node :initarg :node :initform nil :reader wasm-encode-error-node)
   (message :initarg :message :initform "no binary encoding"
            :reader wasm-encode-error-message))
  (:report (lambda (c s)
             (format s "Cannot encode ~A as WebAssembly binary: ~A"
                     (wasm-encode-error-node c) (wasm-encode-error-message c))))
  (:documentation "A model the binary format cannot hold. NODE is the model object."))

(defun skip-section (&optional condition)
  "Invoke the SKIP-SECTION restart for CONDITION: keep the malformed custom section
as a plain custom-section field and go on reading. Returns NIL when no such
restart is active."
  (let ((restart (find-restart 'skip-section condition)))
    (when restart (invoke-restart restart))))

(define-condition wasm-validation-error (wasm-error)
  ((message :initarg :message :initform "invalid module"
            :reader wasm-validation-error-message)
   (field :initarg :field :initform nil :reader wasm-validation-error-field)
   (index :initarg :index :initform nil :reader wasm-validation-error-index)
   (instruction :initarg :instruction :initform nil
                :reader wasm-validation-error-instruction)
   (path :initarg :path :initform nil :reader wasm-validation-error-path)
   (expected :initarg :expected :initform nil :reader wasm-validation-error-expected)
   (actual :initarg :actual :initform nil :reader wasm-validation-error-actual))
  (:report (lambda (c s) (funcall 'report-validation-error c s)))
  (:documentation "A module, field or instruction sequence that does not validate.
MESSAGE in the reference interpreter's wording; FIELD the field checked (NIL in a
bare sequence or for a module-level rule); INDEX an idx naming FIELD in its index
space; INSTRUCTION the instruction node (NIL at the end of an expression); PATH
where in FIELD; EXPECTED / ACTUAL the operand types for type errors, bottom
first. The SKIP-FIELD restart goes on with the next field."))
