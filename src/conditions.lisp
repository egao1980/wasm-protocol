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

(define-condition wat-unknown-identifier (wat-syntax-error)
  ((name :initarg :name :initform nil :reader wat-unknown-identifier-name)
   (space :initarg :space :initform nil :reader wat-unknown-identifier-space))
  (:documentation "An $id that names nothing in its index space. The USE-VALUE
restart resolves it to an integer index, keeping the name."))

(defun skip-field (&optional condition)
  "Invoke the SKIP-FIELD restart for CONDITION: drop the module field being read
and go on with the next one. Returns NIL when no such restart is active."
  (let ((restart (find-restart 'skip-field condition)))
    (when restart (invoke-restart restart))))
