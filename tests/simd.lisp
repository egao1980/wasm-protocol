(in-package #:wasm-protocol/tests)

;;; WebAssembly 3.0 slice 5 (wasm-protocol#34): fixed-width and relaxed SIMD.
;;; v128 in the model, printer, binary format, validator and .wast scripts.

(defun v128-bits (string)
  "The bits of the first v128.const in the first function of the module STRING."
  (let ((insn (find-op :v128.const (func-body (first-func string)))))
    (and insn (first (instruction-args insn)))))

(defun const-bits (shape-and-lanes)
  (v128-bits (format nil "(module (func (result v128) (v128.const ~A)))" shape-and-lanes)))

(defun printed-i32x4-lanes (text)
  "The four lane tokens after the first \"v128.const i32x4 \" in TEXT, or NIL."
  (let ((start (search "v128.const i32x4 " text)))
    (when start
      (let ((pos (+ start (length "v128.const i32x4 ")))
            (lanes '()))
        (dotimes (i 4 (nreverse lanes))
          (let ((end (or (position-if (lambda (ch) (member ch '(#\Space #\)))) text :start pos)
                         (length text))))
            (push (subseq text pos end) lanes)
            (setf pos (1+ end))))))))

(defun hex-lane-value (token)
  "TOKEN as an unsigned hex literal 0x..., or NIL."
  (and (> (length token) 2)
       (string= "0x" token :end2 2)
       (parse-integer (remove #\_ token) :start 2 :radix 16 :junk-allowed t)))

;;; Model

(deftest simd-v128-type
  (let ((f (first-func "(module (func (param v128) (result v128) (local v128) (local.get 0)))")))
    (ok (vt= (cdr (first (type-use-params (func-type-use f)))) :v128) "v128 param")
    (ok (eq :v128 (num-type-kind (cdr (first (type-use-params (func-type-use f)))))) "num-type-kind :v128")
    (ok (vt= (first (type-use-results (func-type-use f))) :v128) "v128 result")
    (ok (vt= (cdr (first (func-locals f))) :v128) "v128 local"))
  (ok (typep (vt :v128) 'num-type) "designator :v128")
  (let ((g (first (module-globals (m "(module (global (mut v128) (v128.const i64x2 1 2)))")))))
    (ok (vt= (global-val-type g) :v128) "v128 global")
    (ok (equal '(:v128.const) (ops (global-init g))))))

(deftest simd-v128-const-bits
  (ok (eql #x00000004000000030000000200000001 (const-bits "i32x4 1 2 3 4")) "lane 0 in the low bits")
  (ok (eql #x0F0E0D0C0B0A09080706050403020100
           (const-bits "i8x16 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15")))
  (ok (eql #x7FFF000000000000000000008000FFFF (const-bits "i16x8 -1 -32768 0 0 0 0 0 32767"))
      "signed lanes as their unsigned bits")
  (ok (eql #x7FFF000000000000000000008000FFFF (const-bits "i16x8 65535 32768 0 0 0 0 0 0x7fff"))
      "unsigned and hex lanes")
  (ok (eql #x0000000000000002FFFFFFFFFFFFFFFF (const-bits "i64x2 -1 2")))
  (ok (eql #x7F8000017F800000800000003F800000 (const-bits "f32x4 1.0 -0 inf nan:0x1"))
      "float lanes: bits as written, NaN payload kept")
  (ok (eql #xFFF00000000000007FF0000000000004 (const-bits "f64x2 nan:0x4 -inf")))
  (ok (eql 0 (const-bits "i8x16 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0")))
  (ok (eql (1- (expt 2 128)) (const-bits "i32x4 -1 -1 -1 -1")) "all ones: unsigned"))

(defparameter *simd-wat*
  "(module (memory 1)
  (func $f (param $v v128) (param $w v128) (param $i i32) (result v128)
    (drop (i8x16.extract_lane_s 15 (local.get $v)))
    (drop (i32x4.replace_lane 2 (local.get $v) (i32.const 7)))
    (drop (i8x16.shuffle 0 17 2 19 4 21 6 23 8 25 10 27 12 29 14 31 (local.get $v) (local.get $w)))
    (drop (v128.load offset=16 align=8 (local.get $i)))
    (drop (v128.load8_lane offset=1 7 (local.get $i) (local.get $v)))
    (v128.store64_lane align=4 1 (local.get $i) (local.get $v))
    (drop (i16x8.relaxed_q15mulr_s (local.get $v) (local.get $w)))
    (f32x4.relaxed_madd (local.get $v) (local.get $w) (local.get $v))))")

(deftest simd-instructions-model
  (let ((body (func-body (first-func *simd-wat*))))
    (let ((x (find-op :i8x16.extract_lane_s body)))
      (ok x "i8x16.extract_lane_s read")
      (ok (and x (equal '(15) (instruction-args x))) "extract_lane args (lane)"))
    (let ((r (find-op :i32x4.replace_lane body)))
      (ok (and r (equal '(2) (instruction-args r))) "replace_lane args (lane)"))
    (let ((s (find-op :i8x16.shuffle body)))
      (ok (and s (equal '((0 17 2 19 4 21 6 23 8 25 10 27 12 29 14 31)) (instruction-args s)))
          "shuffle args (lanes): a list of 16 integers"))
    (let* ((l (find-op :v128.load body))
           (a (and l (first (instruction-args l)))))
      (ok (typep a 'memarg) "v128.load args (memarg)")
      (when (typep a 'memarg)
        (ok (= 16 (memarg-offset a)))
        (ok (= 8 (memarg-align a)))))
    (let ((l (find-op :v128.load8_lane body)))
      (ok (and l (= 2 (length (instruction-args l)))) "lane loads: args (memarg lane)")
      (when (and l (typep (first (instruction-args l)) 'memarg))
        (ok (= 1 (memarg-offset (first (instruction-args l)))))
        (ok (= 1 (memarg-align (first (instruction-args l)))) "natural alignment of an 8-bit lane")
        (ok (eql 7 (second (instruction-args l))))))
    (let ((s (find-op :v128.store64_lane body)))
      (ok (and s (typep (first (instruction-args s)) 'memarg)
               (= 4 (memarg-align (first (instruction-args s))))
               (eql 1 (second (instruction-args s))))
          "lane stores: (memarg lane)"))
    (ok (find-op :i16x8.relaxed_q15mulr_s body) "relaxed SIMD: ordinary instructions")
    (ok (find-op :f32x4.relaxed_madd body))
    (let ((l (find-op :v128.load8_lane (func-body (first-func "(module (memory 1) (func (param i32 v128) (result v128) (v128.load8_lane 3 (local.get 0) (local.get 1))))")))))
      (ok (and l (eql 3 (second (instruction-args l)))) "a single number is the lane"))))

(deftest simd-text-malformed
  (ok (syntax-error-of (m "(module (func (result v128) (v128.const i32x4 1 2 3)))")) "too few lanes")
  (ok (syntax-error-of (m "(module (func (result v128) (v128.const i32x4 1 2 3 4 5)))")) "too many lanes")
  (ok (syntax-error-of (m "(module (func (result v128) (v128.const i8x16 256 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0)))"))
      "i8 lane out of range")
  (ok (syntax-error-of (m "(module (func (result v128) (v128.const 0 0 0 0)))")) "a shape is required")
  (ok (syntax-error-of (m "(module (func (result v128) (v128.const i32x8 0 0 0 0)))")) "unknown shape")
  (ok (syntax-error-of (m "(module (func (param v128) (result v128) (i8x16.shuffle 0 1 2 3 (local.get 0) (local.get 0))))"))
      "shuffle needs 16 lanes")
  (ok (syntax-error-of (m "(module (func (result v128) (v128.const f32x4 nan:canonical 0 0 0)))"))
      "nan:canonical only in .wast results"))

;;; Printer

(deftest simd-printer
  (let ((text (printed "(module (func (result v128) (v128.const i8x16 1 0 0 0 2 0 0 0 3 0 0 0 255 255 255 255)))")))
    (ok (contains "(result v128)" text))
    (ok (contains "v128.const i32x4 " text) "written as i32x4")
    (ok (not (contains "i8x16" text)) "the written shape is not kept")
    (let ((lanes (printed-i32x4-lanes text)))
      (ok (equal '(1 2 3 #xFFFFFFFF) (mapcar #'hex-lane-value lanes))
          "four unsigned hex lanes, lane 0 first")))
  (dolist (style '(:folded :flat))
    (let ((text (printed *simd-wat* :style style)))
      (ok (contains "i8x16.extract_lane_s 15" text) (format nil "~(~A~): extract_lane" style))
      (ok (contains "i32x4.replace_lane 2" text))
      (ok (contains "i8x16.shuffle 0 17 2 19 4 21 6 23 8 25 10 27 12 29 14 31" text))
      (ok (contains "v128.load offset=16 align=8" text))
      (ok (contains "v128.load8_lane offset=1 7" text))
      (ok (contains "v128.store64_lane align=4 1" text))
      (ok (contains "f32x4.relaxed_madd" text))))
  (let ((module (m *simd-wat*)))
    (ok (round-trip-p module :folded))
    (ok (round-trip-p module :flat))))

(deftest simd-printer-keeps-bits
  (dolist (const '("i8x16 -128 127 0 1 2 3 4 5 6 7 8 9 10 11 12 255"
                   "i16x8 -1 -32768 0 0 0 0 0 32767"
                   "i32x4 0xffffffff 0 -2147483648 1"
                   "i64x2 -9223372036854775808 0xffffffffffffffff"
                   "f32x4 1.5 -0 -inf nan:0x1"
                   "f32x4 -nan nan:0x200000 0x1p-149 -0x1.fffffep+127"
                   "f64x2 nan:0x8000000000001 -nan:0x4"
                   "f64x2 0x1p-1074 -inf"))
    (let* ((text (format nil "(module (func (result v128) (v128.const ~A)))" const))
           (bits (v128-bits text))
           (again (v128-bits (write-wat (m text)))))
      (ok (and bits (eql bits again)) (format nil "v128.const ~A: bits kept" const))
      (ok (round-trip-p (m text) :flat)))))

;;; Binary: wasmtime 51.0.0 wat2wasm (the wat crate), as tests/fixtures/gen_reference.py.

(defun simd-octets (string)
  (write-wasm (m string) :names nil :comments nil))

(deftest simd-binary
  (ok (equalp (hex-octets "0061736d0100000001060160017b017b030201000a0601040020000b")
              (simd-octets "(module (func (param v128) (result v128) (local.get 0)))"))
      "value type v128 0x7B")
  (ok (equalp (hex-octets "0061736d010000000105016000017b030201000a16011400fd0c010000000200000003000000040000000b")
              (simd-octets "(module (func (result v128) (v128.const i32x4 1 2 3 4)))"))
      "v128.const: 0xFD 0x0C and 16 bytes, little-endian")
  (ok (equalp (hex-octets "0061736d0100000001070160027b7b017b030201000a1a01180020002001fd0d001102130415061708190a1b0c1d0e1f0b")
              (simd-octets "(module (func (param v128 v128) (result v128) (i8x16.shuffle 0 17 2 19 4 21 6 23 8 25 10 27 12 29 14 31 (local.get 0) (local.get 1))))"))
      "i8x16.shuffle 0xFD 0x0D and 16 lane bytes")
  (ok (equalp (hex-octets "0061736d0100000001110360027f7b017b60027f7b0060017f017b0305040001020205030100010a2b040b0020002001fd540001070b0b0020002001fd5b0200010b08002000fd0003100b08002000fd5c02000b")
              (simd-octets "(module (memory 1) (func (param i32 v128) (result v128) (v128.load8_lane offset=1 7 (local.get 0) (local.get 1))) (func (param i32 v128) (v128.store64_lane align=4 1 (local.get 0) (local.get 1))) (func (param i32) (result v128) (v128.load offset=16 align=8 (local.get 0))) (func (param i32) (result v128) (v128.load32_zero (local.get 0))))"))
      "memory ops: memarg, then the lane byte for lane loads and stores")
  (ok (equalp (hex-octets "0061736d0100000001080160027b7c027f7b030201000a10010e002000fd1b0320002001fd22010b")
              (simd-octets "(module (func (param v128 f64) (result i32 v128) (i32x4.extract_lane 3 (local.get 0)) (f64x2.replace_lane 1 (local.get 0) (local.get 1))))"))
      "extract_lane / replace_lane: one lane byte")
  (ok (equalp (hex-octets "0061736d0100000001080160037b7b7b017b030201000a1901170020002001fd800220012002fd850220012002fd93020b")
              (simd-octets "(module (func (param v128 v128 v128) (result v128) (i32x4.relaxed_dot_i8x16_i7x16_add_s (f32x4.relaxed_madd (i8x16.relaxed_swizzle (local.get 0) (local.get 1)) (local.get 1) (local.get 2)) (local.get 1) (local.get 2))))"))
      "relaxed SIMD: u32 opcodes 0x100, 0x105, 0x113")
  (ok (equalp (hex-octets "0061736d0100000001070160027b7b017b030201000a0e010c0020002001fdae01fdfe010b")
              (simd-octets "(module (func (param v128 v128) (result v128) (f64x2.convert_low_i32x4_s (i32x4.add (local.get 0) (local.get 1)))))"))
      "opcodes from 0x80 take two LEB128 bytes")
  (ok (equalp (hex-octets "0061736d01000000062b027b00fd0cffffffffffffffff02000000000000000b7b01fd0c0000803f000000800000807f0100807f0b")
              (simd-octets "(module (global v128 (v128.const i64x2 -1 2)) (global (mut v128) (v128.const f32x4 1 -0 inf nan:0x1)))"))
      "v128 globals with v128.const init"))

(deftest simd-binary-read
  (let* ((module (read-wasm (hex-octets "0061736d0100000001110360027f7b017b60027f7b0060017f017b0305040001020205030100010a2b040b0020002001fd540001070b0b0020002001fd5b0200010b08002000fd0003100b08002000fd5c02000b")))
         (funcs (module-funcs module)))
    (ok (equal '(:local.get :local.get :v128.load8_lane) (ops (func-body (first funcs)))))
    (let ((l (third (func-body (first funcs)))))
      (ok (and l (eql 7 (second (instruction-args l)))) "lane read")
      (ok (and l (typep (first (instruction-args l)) 'memarg)
               (= 1 (memarg-offset (first (instruction-args l))))))))
  (let ((module (read-wasm (hex-octets "0061736d0100000001080160037b7b7b017b030201000a1901170020002001fd800220012002fd850220012002fd93020b"))))
    (ok (equal '(:local.get :local.get :i8x16.relaxed_swizzle :local.get :local.get :f32x4.relaxed_madd
                 :local.get :local.get :i32x4.relaxed_dot_i8x16_i7x16_add_s)
               (ops (func-body (first (module-funcs module)))))
        "relaxed opcodes read"))
  (let ((module (read-wasm (hex-octets "0061736d010000000105016000017b030201000a16011400fd0c010000000200000003000000040000000b"))))
    (ok (eql #x00000004000000030000000200000001
             (first (instruction-args (first (func-body (first (module-funcs module)))))))
        "v128.const read as one unsigned integer"))
  (let ((module (m *simd-wat*)))
    (ok (wasm-equal (read-wasm (write-wasm module)) (module-binary-form module)) "binary round trip")
    (ok (wasm-equal (read-wasm (write-wasm module :names nil :comments nil))
                    (module-binary-form (read-wasm (write-wasm module :names nil :comments nil))))
        "reads stably without names"))
  (ok (binary-error-of (read-wasm (hex-octets "0061736d010000000105016000017b030201000a08010600fdffff030b")))
      "an unknown 0xFD opcode (0xFFFF) is malformed"))

;;; Validation

(deftest simd-validation
  (dolist (text '("(module (memory 1) (global $g (mut v128) (v128.const i32x4 0 0 0 0)) (func (param v128) (result v128) (local v128) (local.set 1 (select (local.get 0) (global.get $g) (i32.const 1))) (block (result v128) (select (result v128) (local.get 1) (local.get 0) (i32.const 0)))))"
                  "(module (memory 1) (func (param v128) (result v128) (v128.load64_lane align=8 1 (i32.const 0) (local.get 0))))"
                  "(module (func (param v128 v128 v128) (result v128) (i8x16.relaxed_laneselect (local.get 0) (local.get 1) (local.get 2))))"
                  "(module (func (param v128 v128) (result v128) (i8x16.shuffle 31 30 29 28 27 26 25 24 23 22 21 20 19 18 17 16 (local.get 0) (local.get 1))))"
                  "(module (func (param v128) (result i64) (i64x2.extract_lane 1 (local.get 0))))"
                  "(module (func (param f32 f32 f32 f32) (result v128) (f32x4.replace_lane 3 (f32x4.replace_lane 2 (f32x4.replace_lane 1 (f32x4.splat (local.get 0)) (local.get 1)) (local.get 2)) (local.get 3))))"))
    (ok (null (validation-message (m text))) (subseq text 0 (min 60 (length text)))))
  (ok (null (validation-message (m *simd-wat*))))
  (dolist (row '(("(module (func (param v128) (result i32) (i8x16.extract_lane_s 16 (local.get 0))))" "invalid lane index")
                 ("(module (func (param v128 i64) (result v128) (i64x2.replace_lane 2 (local.get 0) (local.get 1))))" "invalid lane index")
                 ("(module (memory 1) (func (param v128) (result v128) (v128.load32_lane 4 (i32.const 0) (local.get 0))))" "invalid lane index")
                 ("(module (func (param v128 v128) (result v128) (i8x16.shuffle 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 32 (local.get 0) (local.get 1))))" "invalid lane index")
                 ("(module (memory 1) (func (result v128) (v128.load align=32 (i32.const 0))))" "alignment must not be larger than natural")
                 ("(module (memory 1) (func (param v128) (result v128) (v128.load16_lane align=4 0 (i32.const 0) (local.get 0))))" "alignment must not be larger than natural")
                 ("(module (memory 1) (func (result v128) (v128.load64_splat align=16 (i32.const 0))))" "alignment must not be larger than natural")
                 ("(module (memory 1) (func (param v128) (v128.store8_lane align=2 0 (i32.const 0) (local.get 0))))" "alignment must not be larger than natural")
                 ("(module (func (param v128) (result v128) (i32x4.add (local.get 0) (i32.const 0))))" "type mismatch")
                 ("(module (func (param v128) (result i32) (f32x4.extract_lane 0 (local.get 0))))" "type mismatch")))
    (ok (equal (second row) (validation-message (m (first row))))
        (format nil "~A: ~A" (second row) (subseq (first row) 0 (min 70 (length (first row))))))))

;;; .wast

(deftest simd-wast-patterns
  (let ((commands (read-wast (w "(module (func (export `id`) (param v128) (result v128) (local.get 0)))
(assert_return (invoke `id` (v128.const i8x16 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15))
               (v128.const i32x4 0x03020100 0x07060504 0x0b0a0908 0x0f0e0d0c))
(assert_return (invoke `id` (v128.const f32x4 nan 1 nan:0x600000 2))
               (v128.const f32x4 nan:canonical 1 nan:arithmetic 2))
(assert_return (invoke `id` (v128.const f64x2 nan -nan))
               (v128.const f64x2 nan:arithmetic nan:canonical))
(assert_return (invoke `id` (v128.const i16x8 1 2 3 4 5 6 7 8))
               (either (v128.const i16x8 0 0 0 0 0 0 0 0)
                       (v128.const i16x8 1 2 3 4 5 6 7 8)))"))))
    (ok (equal '(:module :assert-return :assert-return :assert-return :assert-return)
               (mapcar #'wast-command-kind commands))
        "lane patterns and either read")
    (ok (equal '(1 2 4 6 8) (mapcar #'wast-command-line commands)))
    (let ((arg (first (wast-action-args (wast-command-action (second commands))))))
      (ok (eq :v128.const (instruction-op arg)) "a v128.const action argument")
      (ok (eql #x0F0E0D0C0B0A09080706050403020100 (first (instruction-args arg)))
          "its bits, one unsigned integer"))
    (let ((expected (wast-command-expected (second commands))))
      (ok (= 1 (length expected)) "one result")
      (ok (and expected (eq :v128.const (instruction-op (first expected)))
               (eql #x0F0E0D0C0B0A09080706050403020100 (first (instruction-args (first expected)))))
          "a result with number lanes only: the bits"))
    (let ((expected (wast-command-expected (third commands))))
      (ok (= 1 (length expected)) "a result with NaN lane patterns: one result")
      (ok (and expected (eq :v128.const (instruction-op (first expected)))))))
  (ok (syntax-error-of (read-wast (w "(assert_return (invoke `f`) (v128.const i32x4 nan:canonical 0 0 0))")))
      "NaN patterns only in float shapes")
  (ok (syntax-error-of (read-wast (w "(assert_return (invoke `f`) (v128.const i32x4 0 0 0))")))
      "lane count checked in results too"))
