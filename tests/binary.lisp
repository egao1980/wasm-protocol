(in-package #:wasm-protocol/tests)

;;; Binary writer and reader (slice 2): surface, curated fixtures against the
;;; wat crate, encodings and what module-binary-form normalises.

(defparameter *small*
  "(module (func $id (export `id`) (param $x i32) (result i32) (local.get $x)))")

(deftest write-wasm-octets
  (let ((octets (write-wasm (m *small*))))
    (ok (typep octets '(simple-array (unsigned-byte 8) (*))))
    (ok (equalp *header* (subseq octets 0 8)) "magic and version 1")))

(deftest read-wasm-octet-vectors
  (let* ((mod (m *small*))
         (octets (write-wasm mod))
         (expected (module-binary-form mod))
         (adjustable (make-array (length octets) :element-type '(unsigned-byte 8)
                                                 :adjustable t :fill-pointer (length octets))))
    (replace adjustable octets)
    (ok (typep (read-wasm octets) 'wasm-module))
    (ok (wasm-equal expected (read-wasm octets)) "simple octet vector")
    (ok (wasm-equal expected (read-wasm adjustable)) "adjustable octet vector with fill pointer")))

(deftest wasm-streams-and-pathnames
  (let* ((mod (m *small*))
         (octets (write-wasm mod))
         (expected (module-binary-form mod)))
    (uiop:with-temporary-file (:pathname path :type "wasm")
      (delete-file path)
      (ok (eq mod (write-wasm mod :stream path)) "a pathname destination returns the module")
      (ok (equalp octets (file-octets path)) "the file is created")
      (ok (eq mod (write-wasm mod :stream path)) "and superseded")
      (ok (equalp octets (file-octets path)) "superseded, not appended")
      (ok (wasm-equal expected (read-wasm path)) "a pathname source")
      (with-open-file (s path :direction :output :element-type '(unsigned-byte 8)
                              :if-exists :supersede)
        (ok (eq mod (write-wasm mod :stream s)) "a binary stream destination returns the module"))
      (ok (equalp octets (file-octets path)))
      (with-open-file (s path :element-type '(unsigned-byte 8))
        (ok (wasm-equal expected (read-wasm s)) "a binary input stream source")))))

;;; Curated fixtures: tests/fixtures/binary/*.wat and the wat crate's .wasm.

(defparameter *not-canonical* '("normalised")
  "Curated fixtures written in text forms the model does not keep (an empty else
arm, element items written as expressions that are all ref.func, an explicit
(table 0) or (memory 0)); the reference encoder keeps them and picks other
encodings. Compared as models only; see normalised.wat and the brief.")

(deftest curated-fixtures-present
  (ok (equal '("control" "customs" "elem-data" "locals" "memory" "names" "normalised"
               "numeric" "reference" "sections")
             (curated-names)))
  (dolist (name (curated-names))
    (ok (probe-file (curated name "wasm")) (format nil "~A.wasm" name))))

(deftest curated-octets
  (dolist (name (curated-names))
    (unless (member name *not-canonical* :test #'string=)
      (let ((ours (handler-case (write-wasm (read-wat (curated name "wat")) :comments nil)
                    (error (c) (princ-to-string c)))))
        (ok (equalp (file-octets (curated name "wasm")) ours)
            (format nil "~A.wasm octet for octet: ~A" name
                    (if (stringp ours) ours "differs")))))))

(deftest curated-models
  (dolist (name (curated-names))
    (let ((result (outcome (lambda ()
                             (wasm-equal (read-wasm (curated name "wasm"))
                                         (module-binary-form (read-wat (curated name "wat"))
                                                             :comments nil))))))
      (ok (eq t result) (format nil "~A: reference read = module-binary-form (~A)" name result)))))

(deftest curated-reference-round-trip
  (dolist (name (curated-names))
    (unless (member name *not-canonical* :test #'string=)
      (let ((reference (file-octets (curated name "wasm"))))
        (ok (equalp reference (outcome-octets (lambda () (write-wasm (read-wasm reference)))))
            (format nil "~A.wasm read and written back unchanged" name))))))

;;; Encodings: LEB128 edges and float bit patterns, checked against the wat crate.

(deftest-parametrize constant-encoding
    ((text hex)
     ("i32.const -2147483648" "0061736d010000000105016000017f030201000a0a0108004180808080780b")
     ("i32.const 2147483647" "0061736d010000000105016000017f030201000a0a01080041ffffffff070b")
     ("i32.const -1" "0061736d010000000105016000017f030201000a06010400417f0b")
     ("i32.const 0" "0061736d010000000105016000017f030201000a0601040041000b")
     ("i32.const 63" "0061736d010000000105016000017f030201000a06010400413f0b")
     ("i32.const 64" "0061736d010000000105016000017f030201000a0701050041c0000b")
     ("i32.const -64" "0061736d010000000105016000017f030201000a0601040041400b")
     ("i32.const -65" "0061736d010000000105016000017f030201000a0701050041bf7f0b")
     ("i32.const 8191" "0061736d010000000105016000017f030201000a0701050041ff3f0b")
     ("i32.const -8193" "0061736d010000000105016000017f030201000a0801060041ffbf7f0b")
     ("i64.const -9223372036854775808" "0061736d010000000105016000017e030201000a0f010d00428080808080808080807f0b")
     ("i64.const 9223372036854775807" "0061736d010000000105016000017e030201000a0f010d0042ffffffffffffffffff000b")
     ("i64.const 4294967296" "0061736d010000000105016000017e030201000a0a0108004280808080100b")
     ("i64.const -4294967297" "0061736d010000000105016000017e030201000a0a01080042ffffffff6f0b")
     ("f32.const nan:0x200001" "0061736d010000000105016000017d030201000a09010700430100a07f0b")
     ("f32.const -0" "0061736d010000000105016000017d030201000a0901070043000000800b")
     ("f32.const -nan:0x7fffff" "0061736d010000000105016000017d030201000a0901070043ffffffff0b")
     ("f32.const inf" "0061736d010000000105016000017d030201000a09010700430000807f0b")
     ("f64.const -0" "0061736d010000000105016000017c030201000a0d010b004400000000000000800b")
     ("f64.const nan:0x1" "0061736d010000000105016000017c030201000a0d010b0044010000000000f07f0b")
     ("f64.const -inf" "0061736d010000000105016000017c030201000a0d010b0044000000000000f0ff0b"))
  (let* ((mod (m (format nil "(module (func (result ~A) (~A)))" (subseq text 0 3) text)))
         (reference (hex-octets hex))
         (args (instruction-args (first (func-body (first (module-funcs mod)))))))
    (ok (equalp reference (outcome-octets (lambda () (write-wasm mod)))) "octets")
    (ok (eq t (outcome (lambda ()
                         (equal args (instruction-args
                                      (first (func-body (first (module-funcs (read-wasm reference))))))))))
        "the value read back")))

;;; What module-binary-form normalises.

(defparameter *implicit*
  "(module (type $a (func (param i32))) (table 1 funcref)
     (func (param i32))
     (func (param i64) (result i32) (i32.const 0))
     (func (call_indirect (param f32) (f32.const 0) (i32.const 0))
           (block (param i32) (result i32 i32) (i32.const 0)) unreachable)
     (func (param i64) (result i32) (i32.const 1)))")

(deftest implicit-types
  (let* ((mod (m *implicit*))
         (form (module-binary-form mod))
         (types (module-types form))
         (funcs (module-funcs form))
         (third-body (func-body (third funcs))))
    (ok (= 5 (length types)) "one explicit type, four implicit ones appended")
    (ok (equal '("a" nil nil nil nil) (mapcar #'type-def-name types)))
    (ok (equal '(((:i32) ()) ((:i64) (:i32)) (() ()) ((:f32) ()) ((:i32) (:i32 :i32)))
               (mapcar (lambda (td) (signature (type-def-type td))) types))
        "first equal type reused, new ones in field then body order")
    (ok (every #'type-def-final types))
    (ok (equal '(0 1 2 1) (mapcar (lambda (f) (idx-value (type-use-index (func-type-use f)))) funcs))
        "every function type use gets its index")
    (ok (equal "a" (idx-name (type-use-index (func-type-use (first funcs))))))
    (ok (equal '((:i64) (:i32))
               (list (mapcar (lambda (p) (num-type-kind (cdr p)))
                             (type-use-params (func-type-use (fourth funcs))))
                     (mapcar #'num-type-kind (type-use-results (func-type-use (fourth funcs)))))))
    (ok (eql 3 (idx-value (type-use-index (second (instruction-args (find-op :call_indirect third-body)))))))
    (ok (eql 4 (idx-value (type-use-index (instruction-block-type (find-op :block third-body))))))
    (ok (equalp (hex-octets "0061736d0100000001170560017f0060017e017f60000060017d0060017f027f7f030504000102010404017000010a210402000b040041000b120043000000004100110300020441000b000b040041010b000b046e616d65040401000161")
                (outcome-octets (lambda () (write-wasm mod))))
        "octets of the wat crate")))

(deftest block-types
  (let* ((short (m "(module (func (block (result i32) (i32.const 1)) drop (block nop)))"))
         (form (module-binary-form short)))
    (ok (= 1 (length (module-types form))) "short forms add no type")
    (ok (null (type-use-index (instruction-block-type (find-op :block (func-body (first (module-funcs form))))))))
    (ok (equalp (hex-octets "0061736d01000000010401600000030201000a0e010c00027f41010b1a0240010b0b")
                (outcome-octets (lambda () (write-wasm short))))))
  (let* ((explicit (m "(module (type (func (result i32))) (func (block (type 0) (i32.const 1)) drop))"))
         (form (module-binary-form explicit)))
    (ok (eql 0 (idx-value (type-use-index (instruction-block-type (find-op :block (func-body (first (module-funcs form))))))))
        "an explicit block type index is kept")
    (ok (equalp (hex-octets "0061736d010000000108026000017f600000030201010a0a010800020041010b1a0b")
                (outcome-octets (lambda () (write-wasm explicit)))))))

(deftest binary-field-order
  (let ((form (module-binary-form
               (m "(module (func) (memory 1) (type (func (param i32))) (export `m` (memory 0))
                    (global i32 (i32.const 0)) (data (i32.const 0) `x`) (table 1 funcref)
                    (elem (i32.const 0) func 0) (start 0))"))))
    (ok (equal '(type-def type-def func table memory global wasm-export start
                 element-segment data-segment)
               (class-names (module-fields form))))
    (ok (equal '(((:i32) ()) (() ()))
               (mapcar (lambda (td) (signature (type-def-type td))) (module-types form))))))

(deftest module-binary-form-leaves-its-argument
  (let* ((mod (m *implicit*))
         (copy (m *implicit*))
         (form (module-binary-form mod)))
    (ok (not (eq form mod)))
    (ok (wasm-equal copy mod) "the argument is unchanged")
    (ok (= 1 (length (module-types mod))))
    (ok (null (type-use-index (func-type-use (second (module-funcs mod))))))
    (ok (wasm-equal form (module-binary-form mod)) "same result twice")
    (ok (wasm-equal form (module-binary-form form)) "idempotent")))

;;; Custom sections.

(defparameter *customs*
  (octets *header*
          0 4 1 "x" 1 2                  ; custom x before every section
          1 4 1 #x60 0 0                 ; type section
          0 3 1 "y" 3)                   ; custom y after the last section
  "Two unknown custom sections around a type section.")

(deftest unknown-custom-sections
  (let* ((mod (read-wasm *customs*))
         (x (custom-named mod "x"))
         (y (custom-named mod "y")))
    (ok (equal '(custom-section type-def custom-section) (class-names (module-fields mod))))
    (ok (equalp (bytes 1 2) (custom-bytes x)))
    (ok (equal '(:before :type) (custom-placement x)))
    (ok (equalp (bytes 3) (custom-bytes y)))
    (ok (null (custom-placement y)) "after the last section: NIL")
    (ok (equalp *customs* (outcome-octets (lambda () (write-wasm mod)))) "written back in place")))

(deftest custom-placements
  (let ((form (module-binary-form (read-wat (curated "customs" "wat")))))
    (ok (equal '(custom-section type-def custom-section custom-section func memory
                 custom-section custom-section data-segment custom-section custom-section)
               (class-names (module-fields form))))
    (ok (equal '(("first" (:before :type)) ("after-type" (:after :type))
                 ("before-func" (:after :type)) ("after-global" (:after :memory))
                 ("after-code" (:after :code)) ("after-data" nil) ("trailing" nil))
               (mapcar (lambda (c) (list (custom-name c) (custom-placement c)))
                       (module-customs form))))
    (ok (equalp (bytes 0 255) (custom-bytes (custom-named form "after-code"))))))

(defvar *count-binary-nodes* nil)

(defmethod initialize-instance :before ((node instruction) &rest initargs)
  (declare (ignore initargs))
  (when *count-binary-nodes* (incf *count-binary-nodes*)))

(defun read-compact-fixture (bytes)
  (apply #'read-wasm bytes (list :compact t)))

(deftest direct-binary-code
  (let* ((bytes (write-wasm
                 (m "(module (func $f (param $x i32) (result i32)
                       local.get $x if (result i32) i32.const 17 else i32.const 23 end))")))
         (ordinary (read-wasm bytes))
         (packed (handler-case (read-compact-fixture bytes) (error (c) c))))
    (ok (typep packed 'wasm-module) (princ-to-string packed))
    (when (typep packed 'wasm-module)
      (let* ((fn (first (module-funcs packed)))
             (code (func-code fn)))
        (ok (not (listp code)))
        (ok (= 2 (code-length code)))
        (ok (eq :local.get (code-values code 0)))
        (multiple-value-bind (op args use body alt) (code-values code 1)
          (declare (ignore args use))
          (ok (eq op :if))
          (ok (equal '(17) (nth-value 1 (code-values body 0))))
          (ok (equal '(23) (nth-value 1 (code-values alt 0)))))
        (ok (equalp (write-wasm ordinary) (write-wasm packed)))
        (ok (equal '(:local.get :if) (mapcar #'instruction-op (func-body fn)))))
      (let* ((*count-binary-nodes* 0)
             (fresh (read-compact-fixture bytes)))
        (ok (zerop *count-binary-nodes*) "decoder never builds instruction nodes")
        (ok (eq fresh (validate-module fresh)))
        (ok (zerop *count-binary-nodes*) "validator never expands compact code")))))

(deftest direct-invalid-binary
  (let* ((bytes (write-wasm (m "(module (func $bad (result i32)
                                 i32.const 1 f32.const 2 i32.add))")))
         (failure (handler-case (validate-module (read-compact-fixture bytes)) (error (c) c))))
    (ok (typep failure 'wasm-validation-error) (princ-to-string failure))
    (when (typep failure 'wasm-validation-error)
      (ok (equal '(:body 2) (wasm-validation-error-path failure)))
      (ok (eq :i32.add (instruction-op (wasm-validation-error-instruction failure))))
      (ok (vts= (wasm-validation-error-actual failure) '(:i32 :f32)))
      (ok (vts= (wasm-validation-error-expected failure) '(:i32 :i32))))))

(deftest shared-compact-arrays
  (let* ((bytes (write-wasm
                 (m "(module (memory 1) (func (param i32) (result i32)
                       local.get 0 if (result i32)
                         i32.const 9
                       else
                         i32.const 0 i32.load offset=8
                       end))")))
         (module (read-compact-fixture bytes))
         (arm (func-code (first (module-funcs module)))))
    (ok (typep arm 'compact-arm))
    (let* ((ops (compact-opcodes))
           (tags (compact-arm-tags arm))
           (operands (compact-arm-operands arm))
           (extra (svref operands 1))
           (yes (compact-extra-body extra))
           (no (compact-extra-else extra)))
      (ok (eq ops (compact-opcodes)))
      (ok (typep tags '(simple-array (unsigned-byte 16) (2))))
      (ok (typep operands '(simple-vector 2)))
      (ok (eq :local.get (svref ops (logand #xfff (aref tags 0)))))
      (ok (= 2 (ldb (byte 2 12) (aref tags 0))))
      (ok (eql 0 (svref operands 0)))
      (ok (logbitp 14 (aref tags 1)))
      (ok (eq :if (compact-extra-op extra)))
      (ok (null (compact-extra-argument extra)))
      (ok (typep (compact-extra-type extra) 'type-use))
      (ok (eql 0 (compact-extra-nparams extra)))
      (ok (eql 1 (compact-extra-nresults extra)))
      (ok (eql 9 (svref (compact-arm-operands yes) 0)))
      (ok (typep (svref (compact-arm-operands no) 1) 'memarg))
      (ok (eq arm (pack-code arm)))
      (ok (eq no (pack-code (nth-value 4 (code-values arm 1)))))
      (ok (eq module (validate-module module)))
      (ok (eq tags (compact-arm-tags arm)))
      (ok (eq operands (compact-arm-operands arm)))
      (ok (equalp (write-wasm (read-wasm bytes)) (write-wasm module)))
      (ok (null (pack-code nil)))
      (let ((copy (pack-code (func-body (first (module-funcs module))))))
        (ok (typep copy 'compact-arm))
        (ok (equalp tags (compact-arm-tags copy)))
        (ok (eq :i32.load (code-values (nth-value 4 (code-values copy 1)) 1)))))))

;;; Code a backend keeps in its own form.

(defclass foreign-code ()
  ((instructions :initarg :instructions :reader foreign-instructions)))

(defun foreign (instructions)
  (and instructions (make-instance 'foreign-code :instructions instructions)))

(defmethod code-length ((code foreign-code)) (length (foreign-instructions code)))

(defmethod code-values ((code foreign-code) position)
  (multiple-value-bind (op args use body else label comments trailing else-trailing)
      (code-values (foreign-instructions code) position)
    (values op args use (foreign body) (foreign else) label comments trailing else-trailing)))

(defclass foreign-func (func) ())

(defmethod func-code ((func foreign-func)) (foreign (func-body func)))

(deftest write-wasm-from-any-code
  (let* ((text "(module $m (memory 1) (data $d `abc`)
  (func $f (param $x i32) (result i32)
    ;; set up
    (memory.init $d (i32.const 0) (i32.const 0) (i32.const 3))
    (block $out (br_if $out (local.get $x)) (; last ;))
    (if $pick (result i32) (local.get $x)
      (then (i32.const 17) ;; then arm
      )
      (else (loop $again (result i32) (i32.const 23)) ;; else arm
      )))
  (func $g ;; no blocks
    nop))")
         (bytes (write-wasm (m text)))
         (tree (read-wasm bytes))
         (packed (read-compact-fixture bytes))
         (foreign (read-wasm bytes)))
    (dolist (func (module-funcs foreign)) (change-class func 'foreign-func))
    (loop for (names comments) in '((t t) (t nil) (nil t) (nil nil))
          for expected = (write-wasm tree :names names :comments comments)
          do (ok (equalp expected (write-wasm packed :names names :comments comments))
                 (format nil "packed code, names ~A, comments ~A" names comments))
             (ok (equalp expected (write-wasm foreign :names names :comments comments))
                 (format nil "foreign code, names ~A, comments ~A" names comments)))
    (ok (equalp bytes (write-wasm packed)) "names and comments are all there")
    (ok (eq foreign (validate-module foreign)))
    (let ((*count-binary-nodes* 0))
      (write-wasm packed)
      (ok (zerop *count-binary-nodes*) "the writer never expands packed code"))))

(deftest encode-error-names-an-instruction
  (let* ((mod (m "(module (func nop i32.const 1 drop))"))
         (func (first (module-funcs mod))))
    (reinitialize-instance (second (func-body func)) :args '(:one))
    (change-class func 'foreign-func)
    (let* ((c (handler-case (write-wasm mod) (wasm-encode-error (c) c)))
           (node (and (typep c 'wasm-encode-error) (wasm-encode-error-node c))))
      (ok (typep node 'instruction))
      (ok (equal '(:i32.const (:one))
                 (and node (list (instruction-op node) (instruction-args node))))))))
