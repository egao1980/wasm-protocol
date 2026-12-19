(in-package #:wasm-protocol/engine-tests)

;;; Slice 4: conditions of running code.

(defparameter *trap-classes*
  '((wasm-unreachable wasm-trap "unreachable executed")
    (wasm-memory-out-of-bounds wasm-out-of-bounds "out of bounds memory access")
    (wasm-table-out-of-bounds wasm-out-of-bounds "out of bounds table access")
    (wasm-integer-divide-by-zero wasm-trap "integer divide by zero")
    (wasm-integer-overflow wasm-trap "integer overflow")
    (wasm-invalid-conversion wasm-trap "invalid conversion to integer")
    (wasm-indirect-call-type-mismatch wasm-trap "indirect call type mismatch")
    (wasm-undefined-element wasm-trap "undefined element")
    (wasm-uninitialized-element wasm-trap "uninitialized element")
    (wasm-null-reference wasm-trap "null reference")
    (wasm-null-function-reference wasm-trap "null function reference")
    (wasm-call-stack-exhausted wasm-exhaustion "call stack exhausted")
    (wasm-fuel-exhausted wasm-exhaustion "fuel exhausted"))
  "(class parent default-message) of every trap class.")

(deftest trap-hierarchy
  (ok (subtypep 'wasm-trap 'wasm-error))
  (ok (subtypep 'wasm-out-of-bounds 'wasm-trap))
  (ok (subtypep 'wasm-exhaustion 'wasm-trap))
  (dolist (row *trap-classes*)
    (ok (subtypep (first row) (second row)) (format nil "~(~A~) under ~(~A~)" (first row) (second row)))
    (ok (subtypep (first row) 'wasm-trap))
    (ok (subtypep (first row) 'error))))

(deftest trap-default-messages
  (dolist (row *trap-classes*)
    (let ((c (make-condition (first row))))
      (ok (equal (third row) (wasm-trap-message c)) (format nil "~(~A~): ~S" (first row) (third row)))
      (ok (starts-with (third row) (princ-to-string c)) "the report starts with the message"))))

(deftest element-trap-messages
  (let ((c (make-condition 'wasm-uninitialized-element :element 2)))
    (ok (equal "uninitialized element 2" (wasm-trap-message c)))
    (ok (eql 2 (wasm-trap-element c))))
  (let ((c (make-condition 'wasm-undefined-element :element 7)))
    (ok (equal "undefined element 7" (wasm-trap-message c)))
    (ok (eql 7 (wasm-trap-element c))))
  (ok (equal "custom" (wasm-trap-message (make-condition 'wasm-unreachable :message "custom")))
      ":message wins"))

(defun spec-trap-texts ()
  "Every distinct assert_trap / assert_exhaustion text of the spec fixtures."
  (let ((texts '()))
    (dolist (path (spec-fixture-files) texts)
      (dolist (command (read-wast path))
        (when (member (wast-command-kind command) '(:assert-trap :assert-exhaustion))
          (pushnew (wast-command-message command) texts :test #'string=))))))

(deftest spec-trap-texts-are-message-prefixes
  (let ((texts (spec-trap-texts)))
    (ok (= 11 (length texts)) (format nil "~D distinct texts" (length texts)))
    (dolist (text texts)
      (ok (find-if (lambda (row)
                     (starts-with text (wasm-trap-message (make-condition (first row) :element 2))))
                   *trap-classes*)
          (format nil "some trap class's message starts with ~S" text)))))

(deftest trap-readers
  (let* ((module (module-of "(module (func $f unreachable))"))
         (func (first (module-funcs module)))
         (insn (first (func-body func)))
         (idx (make-idx 0 :name "f"))
         (c (make-condition 'wasm-unreachable :instance :some-instance :field func :index idx
                                              :instruction insn :path '(:body 0))))
    (ok (eq :some-instance (wasm-trap-instance c)))
    (ok (eq func (wasm-trap-field c)))
    (ok (eq idx (wasm-trap-index c)))
    (ok (eq insn (wasm-trap-instruction c)))
    (ok (equal '(:body 0) (wasm-trap-path c)))
    (ok (starts-with "unreachable executed" (princ-to-string c)))
    (ok (search "$f" (princ-to-string c)) "the report names the function"))
  (let ((c (make-condition 'wasm-integer-overflow)))
    (ok (null (wasm-trap-field c)) "where is NIL when not known")
    (ok (null (wasm-trap-instruction c)))
    (ok (null (wasm-trap-path c)))))

(deftest other-engine-conditions
  (dolist (class '(wasm-host-error wasm-link-error wasm-value-error wasm-access-error
                   wasm-not-supported))
    (ok (subtypep class 'wasm-error) (format nil "~(~A~) is a wasm-error" class))
    (ng (subtypep class 'wasm-trap) (format nil "~(~A~) is not a trap" class)))
  (let* ((cause (make-condition 'simple-error :format-control "boom" :format-arguments '()))
         (h (host '(:i32) '() (lambda (x) (declare (ignore x)) (values)) :name "log"))
         (c (make-condition 'wasm-host-error :cause cause :function h :arguments '(1))))
    (ok (eq cause (wasm-host-error-cause c)))
    (ok (eq h (wasm-host-error-function c)))
    (ok (equal '(1) (wasm-host-error-arguments c)))
    (ok (search "boom" (princ-to-string c)) "the report includes the cause"))
  (let* ((module (module-of "(module (import `m` `n` (func)))"))
         (import (first (module-imports module)))
         (c (make-condition 'wasm-link-error :message "unknown import" :import import)))
    (ok (equal "unknown import" (wasm-link-error-message c)))
    (ok (eq import (wasm-link-error-import c)))
    (ok (null (wasm-link-error-extern c)))
    (ok (starts-with "unknown import" (princ-to-string c)))
    (ok (search "\"m\"" (princ-to-string c)) "the report names the module")
    (ok (search "\"n\"" (princ-to-string c)) "and the name"))
  (let ((c (make-condition 'wasm-value-error :message "type mismatch" :value 1.5
                                             :type (make-val-type :i32))))
    (ok (equal "type mismatch" (wasm-value-error-message c)))
    (ok (eql 1.5 (wasm-value-error-value c)))
    (ok (eq :i32 (val-type-key (wasm-value-error-type c)))))
  (let ((c (make-condition 'wasm-access-error :message "unknown export \"x\"" :object :here)))
    (ok (equal "unknown export \"x\"" (wasm-access-error-message c)))
    (ok (eq :here (wasm-access-error-object c))))
  (let ((c (make-condition 'wasm-not-supported :operation 'snapshot-instance :capability :snapshot)))
    (ok (eq 'snapshot-instance (wasm-not-supported-operation c)))
    (ok (eq :snapshot (wasm-not-supported-capability c)))
    (ok (starts-with "This engine does not support snapshot-instance" (princ-to-string c)))))

;;; WebAssembly 3.0 slice 4 (wasm-protocol#33): uncaught exceptions.

(deftest exception-condition
  (ok (subtypep 'wasm-exception 'wasm-error))
  (ok (subtypep 'wasm-exception 'error))
  (ng (subtypep 'wasm-exception 'wasm-trap) "an uncaught exception is not a trap")
  (let* ((tag (make-host-tag (list (make-val-type :i32) (make-val-type :f64))))
         (object (make-exception-object tag (list 7 1.5d0)))
         (module (module-of "(module (tag $e (param i32 f64)) (func $f unreachable))"))
         (func (first (module-funcs module)))
         (c (make-condition 'wasm-exception :object object :instance :some-instance :field func
                                            :index (make-idx 0 :name "f")
                                            :instruction (first (func-body func)) :path '(:body 0))))
    (ok (eq object (wasm-exception-object c)))
    (ok (eq tag (wasm-exception-tag c)) "the object's tag")
    (ok (equalp (list 7 (f64 #x3FF8000000000000)) (wasm-exception-values c)) "the object's values")
    (ok (starts-with "uncaught exception" (princ-to-string c)) "the report")
    (ok (search "7" (princ-to-string c)) "the report shows the values"))
  (let ((c (make-condition 'wasm-exception
                           :object (make-exception-object (make-host-tag '()) '()))))
    (ok (starts-with "uncaught exception" (princ-to-string c)) "where is optional")))

;;; WebAssembly 3.0 slice 6 (wasm-protocol#35): GC traps.

(defparameter *gc-trap-classes*
  '((wasm-cast-failure wasm-trap "cast failure")
    (wasm-array-out-of-bounds wasm-out-of-bounds "out of bounds array access"))
  "(class parent default-message) of the GC trap classes.")

(defparameter *gc-null-messages*
  '("null structure reference" "null array reference" "null i31 reference")
  "The spec's texts for a null operand of struct, array and i31 instructions:
wasm-null-reference with :message.")

(deftest gc-trap-classes
  (dolist (row *gc-trap-classes*)
    (ok (subtypep (first row) (second row)) (format nil "~(~A~) under ~(~A~)" (first row) (second row)))
    (ok (subtypep (first row) 'wasm-trap))
    (let ((c (ignore-errors (make-condition (first row)))))
      (ok (and c (equal (third row) (wasm-trap-message c))) (format nil "~(~A~): ~S" (first row) (third row)))
      (ok (and c (starts-with (third row) (princ-to-string c))))))
  (ng (subtypep 'wasm-cast-failure 'wasm-out-of-bounds))
  (ng (subtypep 'wasm-array-out-of-bounds 'wasm-memory-out-of-bounds))
  (dolist (text *gc-null-messages*)
    (let ((c (make-condition 'wasm-null-reference :message text)))
      (ok (equal text (wasm-trap-message c)))
      (ok (starts-with text (princ-to-string c))))))

(deftest spec-3-trap-texts-are-message-prefixes
  (let ((texts '()))
    (dolist (path (spec-fixture-files :suite :wg-3.0))
      (dolist (command (read-wast path))
        (when (member (wast-command-kind command) '(:assert-trap :assert-exhaustion))
          (pushnew (wast-command-message command) texts :test #'string=))))
    (ok (member "cast failure" texts :test #'string=) "the GC files are read")
    (dolist (text texts)
      (ok (or (find-if (lambda (row)
                         (starts-with text (wasm-trap-message
                                            (make-condition (first row) :element 2))))
                       (append *trap-classes* *gc-trap-classes*))
              (find-if (lambda (message) (starts-with text message)) *gc-null-messages*))
          (format nil "some trap class's message starts with ~S" text)))))
