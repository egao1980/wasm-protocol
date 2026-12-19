(defpackage #:wasm-protocol/debug-tests
  (:use #:cl #:rove #:wasm-protocol))

(in-package #:wasm-protocol/debug-tests)

;;; Slice 5 (#19, #18): helpers for the debugger tests. Public interface only.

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
  "The ERROR THUNK signals, or NIL. Call it inside the OK form."
  (handler-case (progn (funcall thunk) nil)
    (error (c) c)))

(defmacro caught (form)
  `(condition-of (lambda () ,form)))

(defun not-supported-p (condition operation capability)
  (and (typep condition 'wasm-not-supported)
       (eq operation (wasm-not-supported-operation condition))
       (eq capability (wasm-not-supported-capability condition))))

(defun access-error-p (condition prefix)
  (and (typep condition 'wasm-access-error)
       (starts-with prefix (wasm-access-error-message condition))))

(defun validation-error-p (condition prefix)
  (and (typep condition 'wasm-validation-error)
       (starts-with prefix (wasm-validation-error-message condition))))

(defun type-key (val-type)
  "VAL-TYPE as a keyword (:i32 ...) or (heap-type nullable) for a reference."
  (etypecase val-type
    (num-type (num-type-kind val-type))
    (ref-type (list (ref-type-heap-type val-type) (ref-type-nullable val-type)))))

(defun signature (func-type)
  "(params results) of FUNC-TYPE as type keys."
  (list (mapcar (lambda (param) (type-key (cdr param))) (func-type-params func-type))
        (mapcar #'type-key (func-type-results func-type))))

(defun vt (designator)
  (make-val-type designator))
