(defpackage #:wasm-protocol/engine-tests
  (:use #:cl #:rove #:wasm-protocol #:wasm-protocol/conformance)
  (:export #:test-engine #:test-instance))

(in-package #:wasm-protocol/engine-tests)

;;; Slice 4: helpers for the engine protocol and conformance runner tests.
;;; TEST-ENGINE (tests/test-engine.lisp) is a small test double; the real
;;; interpreter is egao1980/wasm-backend-lisp.

(defun w (string)
  "WAT text from STRING, each backquote turned into a double quote."
  (substitute #\" #\` string))

(defun starts-with (prefix string)
  (and (stringp string)
       (<= (length prefix) (length string))
       (string= prefix string :end2 (length prefix))))

(defun module-of (text)
  (read-wat (w text)))

(defun engine (&rest initargs)
  "A fresh test engine; INITARGS go to MAKE-INSTANCE (:max-depth, :fuel,
:capabilities)."
  (apply #'make-instance 'test-engine initargs))

(defun inst (text &key (engine (engine)) imports (validate t))
  "Instantiate the module TEXT (backquotes as double quotes) on ENGINE."
  (instantiate engine (module-of text) :imports imports :validate validate))

(defun condition-of (thunk)
  "The ERROR THUNK signals, or NIL."
  (handler-case (progn (funcall thunk) nil)
    (error (c) c)))

(defmacro caught (form)
  `(condition-of (lambda () ,form)))

(defmacro value-or-condition (form)
  "FORM's value, or the error it signals. Put it OUTSIDE a test's HANDLER-BIND:
an inner HANDLER-CASE would see the condition first."
  `(handler-case ,form (error (c) c)))

(defun f32 (bits) (make-wasm-float :f32 bits))

(defun f64 (bits) (make-wasm-float :f64 bits))

(defun host (params results function &key name)
  "A host function of type [PARAMS] -> [RESULTS] (val-type keywords)."
  (make-host-function (list params results) function :name name))

(defun val-type-key (val-type)
  "VAL-TYPE as a keyword: :i32 :i64 :f32 :f64 :funcref :externref."
  (if (typep val-type 'num-type)
      (num-type-kind val-type)
      (ecase (ref-type-heap-type val-type)
        (:func :funcref)
        (:extern :externref))))

(defun type-signature (func-type)
  "(params results) of FUNC-TYPE as val-type keywords."
  (list (mapcar (lambda (param) (val-type-key (cdr param))) (func-type-params func-type))
        (mapcar #'val-type-key (func-type-results func-type))))

(defun limits-of (node)
  "(min max) of a table or memory node's limits."
  (let ((limits (if (typep node 'memory) (memory-limits node) (table-limits node))))
    (list (limits-min limits) (limits-max limits))))

(defun engine-fixture (name)
  (asdf:system-relative-pathname
   "wasm-protocol" (concatenate 'string "tests/fixtures/engine/" name)))

(defun octet-vector (&rest octets)
  (coerce octets '(simple-array (unsigned-byte 8) (*))))
