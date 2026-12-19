(in-package #:wasm-protocol)

;;; Slice 5 (#19): every stop of a running call is a WASM-STOP. Defined here,
;;; before the traps and host errors that are stops.

(defvar *current-call* nil
  "The innermost wasm-call running on this thread, or NIL.")

(define-condition wasm-stop ()
  ((call :initarg :call :initform nil :reader wasm-stop-call))
  (:documentation "Mixin of every condition that stops a running call: traps, host
errors, breaks. CALL is the wasm-call stopped, or NIL when not known."))

;;; Slice 4: traps, host, link, value, access and not-supported conditions.
;;; Contract stub: to implement.

;;; Traps. The default text of each class is a private slot whose :initform the
;;; subclass overrides; WASM-TRAP-MESSAGE is a function over it.

(define-condition wasm-trap (wasm-error wasm-stop)
  ((message :initarg :message :initform nil :reader trap-given-message)
   (default-message :initform "trap" :reader trap-default-message)
   (element-in-message :initform nil :reader trap-element-in-message-p)
   (element :initarg :element :initform nil :reader wasm-trap-element)
   (instance :initarg :instance :initform nil :reader wasm-trap-instance)
   (field :initarg :field :initform nil :reader wasm-trap-field)
   (index :initarg :index :initform nil :reader wasm-trap-index)
   (instruction :initarg :instruction :initform nil :reader wasm-trap-instruction)
   (path :initarg :path :initform nil :reader wasm-trap-path))
  (:report (lambda (c s) (funcall 'report-trap c s)))
  (:documentation "A trap of running wasm code, signalled at the trap site before
anything unwinds. INSTANCE, FIELD (a func, data-segment or element-segment), INDEX
(an idx), INSTRUCTION and PATH say where; each is NIL when not known. CALL (of
wasm-stop) is the call stopped."))

(defmacro define-trap (name parent message &key element)
  `(define-condition ,name (,parent)
     ((default-message :initform ,message)
      ,@(when element '((element-in-message :initform t))))
     (:documentation ,(format nil "Trap: ~A." message))))

(define-trap wasm-unreachable wasm-trap "unreachable executed")

(define-condition wasm-out-of-bounds (wasm-trap)
  ((default-message :initform "out of bounds"))
  (:documentation "An access out of the bounds of a memory or table."))

(define-trap wasm-memory-out-of-bounds wasm-out-of-bounds "out of bounds memory access")
(define-trap wasm-table-out-of-bounds wasm-out-of-bounds "out of bounds table access")
(define-trap wasm-integer-divide-by-zero wasm-trap "integer divide by zero")
(define-trap wasm-integer-overflow wasm-trap "integer overflow")
(define-trap wasm-invalid-conversion wasm-trap "invalid conversion to integer")
(define-trap wasm-indirect-call-type-mismatch wasm-trap "indirect call type mismatch")
(define-trap wasm-undefined-element wasm-trap "undefined element" :element t)
(define-trap wasm-uninitialized-element wasm-trap "uninitialized element" :element t)

(define-trap wasm-null-reference wasm-trap "null reference")
(define-trap wasm-null-function-reference wasm-trap "null function reference")

(define-trap wasm-cast-failure wasm-trap "cast failure")

(define-trap wasm-array-out-of-bounds wasm-out-of-bounds "out of bounds array access")

(define-condition wasm-exhaustion (wasm-trap)
  ((default-message :initform "exhaustion"))
  (:documentation "A call ran out of a bounded resource: depth or fuel."))

(define-trap wasm-call-stack-exhausted wasm-exhaustion "call stack exhausted")
(define-trap wasm-fuel-exhausted wasm-exhaustion "fuel exhausted")

(define-trap wasm-interrupted wasm-trap "interrupted")

(defun wasm-trap-message (trap)
  "The :message given, else TRAP's class text; for the element traps followed by
the element index when known."
  (or (trap-given-message trap)
      (format nil "~A~@[ ~D~]" (trap-default-message trap)
              (and (trap-element-in-message-p trap) (wasm-trap-element trap)))))

(defun write-where (stream field index instruction path)
  "Write where FIELD (at INDEX), INSTRUCTION and PATH are: the trap report's
location and frame-description's text."
  (write-string (validation-where field index path) stream)
  (when (typep instruction 'instruction)
    (format stream ", ~A" (op-name (instruction-op instruction))))
  (when path
    (format stream " (~{~(~A~)~^ ~})" path)))

(defun report-trap (trap stream)
  (write-string (wasm-trap-message trap) stream)
  (let ((field (wasm-trap-field trap)))
    (when field
      (write-string ": " stream)
      (write-where stream field (wasm-trap-index trap) (wasm-trap-instruction trap)
                   (wasm-trap-path trap)))))

(defun condition-text (condition)
  "CONDITION's report, or its type when the report itself fails."
  (or (ignore-errors (princ-to-string condition))
      (format nil "~(~A~)" (type-of condition))))

;;; Uncaught exceptions (3.0 slice 4): an error of running code, not a trap.

(define-condition wasm-exception (wasm-error wasm-stop)
  ((object :initarg :object :reader wasm-exception-object)
   (instance :initarg :instance :initform nil :reader wasm-exception-instance)
   (field :initarg :field :initform nil :reader wasm-exception-field)
   (index :initarg :index :initform nil :reader wasm-exception-index)
   (instruction :initarg :instruction :initform nil :reader wasm-exception-instruction)
   (path :initarg :path :initform nil :reader wasm-exception-path))
  (:report (lambda (c s) (funcall 'report-exception c s)))
  (:documentation "An exception no wasm handler catches, signalled with ERROR at the
throw site before anything unwinds (as a trap, but never a wasm-trap). OBJECT is
the exception-object; INSTANCE, FIELD, INDEX, INSTRUCTION and PATH say where, as
for traps (each NIL when not known). CALL (of wasm-stop) is the call stopped."))

(defun wasm-exception-tag (exception)
  "The tag-extern of EXCEPTION's object."
  (exception-object-tag (wasm-exception-object exception)))

(defun wasm-exception-values (exception)
  "The payload of EXCEPTION's object: wasm values for the tag's params."
  (exception-object-values (wasm-exception-object exception)))

(defun exception-value-text (value)
  (if (wasm-float-p value)
      (let ((n (wasm-float-number value)))
        (format nil "~(~A~) ~A" (wasm-float-kind value) (if (keywordp n) (string-downcase n) n)))
      (princ-to-string value)))

(defun report-exception (exception stream)
  (let* ((object (wasm-exception-object exception))
         (tag (exception-object-tag object))
         (name (and (typep tag 'tag-extern) (tag-extern-name tag))))
    (format stream "uncaught exception ~:[~A~;$~A~]~{ ~A~}"
            name (or name tag)
            (mapcar #'exception-value-text (exception-object-values object))))
  (let ((field (wasm-exception-field exception)))
    (when field
      (write-string ": " stream)
      (write-where stream field (wasm-exception-index exception)
                   (wasm-exception-instruction exception) (wasm-exception-path exception)))))

;;; Other errors of running code

(define-condition wasm-host-error (wasm-error wasm-stop)
  ((cause :initarg :cause :initform nil :reader wasm-host-error-cause)
   (function :initarg :function :initform nil :reader wasm-host-error-function)
   (arguments :initarg :arguments :initform nil :reader wasm-host-error-arguments))
  (:report (lambda (c s)
             (let ((f (wasm-host-error-function c)))
               (format s "Host function~@[ ~S~] signalled an error: ~A"
                       (and (typep f 'host-function) (host-function-name f))
                       (condition-text (wasm-host-error-cause c))))))
  (:documentation "A host function's Lisp error, signalled from a handler of the
original (CAUSE). FUNCTION is the host-function, ARGUMENTS its wasm values, CALL
(of wasm-stop) the *CURRENT-CALL* of the host function. Restarts: USE-VALUE (a
list of results) returns those from the host function; RETRY-INSTRUCTION calls
it again."))

(define-condition wasm-link-error (wasm-error)
  ((message :initarg :message :initform "unknown import" :reader wasm-link-error-message)
   (import :initarg :import :initform nil :reader wasm-link-error-import)
   (extern :initarg :extern :initform nil :reader wasm-link-error-extern))
  (:report (lambda (c s)
             (let ((import (wasm-link-error-import c)))
               (write-string (wasm-link-error-message c) s)
               (when (typep import 'wasm-import)
                 (format s ": ~S ~S" (import-module import) (import-name import))))))
  (:documentation "An import the providers do not satisfy: MESSAGE \"unknown import\"
or \"incompatible import type\". IMPORT is the module's wasm-import, EXTERN what
the provider had (NIL when unknown). The USE-VALUE restart supplies an extern,
checked again."))

(define-condition wasm-value-error (wasm-error)
  ((message :initarg :message :initform "type mismatch" :reader wasm-value-error-message)
   (value :initarg :value :initform nil :reader wasm-value-error-value)
   (type :initarg :type :initform nil :reader wasm-value-error-type))
  (:report (lambda (c s)
             (format s "~A: ~S~@[ as ~A~]" (wasm-value-error-message c)
                     (wasm-value-error-value c)
                     (let ((type (wasm-value-error-type c)))
                       (and type (ignore-errors (vt-text type)))))))
  (:documentation "A Lisp value that does not fit a wasm type (\"type mismatch\"), or
a wrong number of arguments or host results (\"arity mismatch\")."))

(define-condition wasm-access-error (wasm-error)
  ((message :initarg :message :initform "invalid access" :reader wasm-access-error-message)
   (object :initarg :object :initform nil :reader wasm-access-error-object))
  (:report (lambda (c s) (write-string (wasm-access-error-message c) s)))
  (:documentation "A host's misuse of an instance or extern (unknown export, not a
function, immutable global, out of bounds). OBJECT is the instance or extern."))

(define-condition wasm-not-supported (wasm-error)
  ((operation :initarg :operation :initform nil :reader wasm-not-supported-operation)
   (capability :initarg :capability :initform nil :reader wasm-not-supported-capability))
  (:report (lambda (c s)
             (format s "This engine does not support ~(~A~)" (wasm-not-supported-operation c))))
  (:documentation "OPERATION needs CAPABILITY, which the engine does not have."))
