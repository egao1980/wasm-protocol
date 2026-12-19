(in-package #:wasm-protocol/tests)

;;; WebAssembly 3.0 slice 6 (wasm-protocol#35): garbage collection. Struct and
;;; array types, packed storage, subtyping, recursion groups, the GC heap types
;;; and instructions in the model, printer, binary format, name section and
;;; validator. Reference encodings: wasmtime 51.0.0 wat2wasm (the wat crate), as
;;; tests/fixtures/gen_reference.py; every module said to be valid validates with
;;; `wasm-tools validate --features all`, every invalid one is refused by it.

(defparameter *gc-wat*
  "(module
  (type $point (struct (field $x (mut i32)) (field $y i64) (field $b (mut i8)) (field i16)))
  (type $bytes (array (mut i8)))
  (type $funcs (array (mut funcref)))
  (rec
    (type $node (sub (struct (field $next (ref null $node)))))
    (type $leaf (sub final $node (struct (field $next (ref null $node)) (field $v i32)))))
  (type $f (func (param anyref) (result i32)))
  (global $g (ref $point) (struct.new $point (i32.const 1) (i64.const 2) (i32.const 3) (i32.const 4)))
  (global $a (ref $bytes) (array.new_fixed $bytes 3 (i32.const 1) (i32.const 2) (i32.const 3)))
  (global $i i31ref (ref.i31 (i32.const 5)))
  (func $use (param $p (ref null $point)) (param $r anyref) (result i32)
    (struct.set $point $x (local.get $p) (i32.const 7))
    (drop (struct.get $point $y (local.get $p)))
    (drop (struct.get_s $point $b (local.get $p)))
    (drop (struct.get_u $point 3 (local.get $p)))
    (drop (struct.new_default $node))
    (drop (array.new $bytes (i32.const 0) (i32.const 4)))
    (drop (array.new_default $bytes (i32.const 4)))
    (drop (array.new_data $bytes $d (i32.const 0) (i32.const 2)))
    (drop (array.new_elem $funcs $e (i32.const 0) (i32.const 1)))
    (drop (array.len (global.get $a)))
    (array.set $bytes (global.get $a) (i32.const 0) (i32.const 9))
    (drop (array.get_u $bytes (global.get $a) (i32.const 0)))
    (drop (array.get_s $bytes (global.get $a) (i32.const 0)))
    (drop (array.get $funcs (array.new_default $funcs (i32.const 1)) (i32.const 0)))
    (array.fill $bytes (global.get $a) (i32.const 0) (i32.const 1) (i32.const 2))
    (array.copy $bytes $bytes (global.get $a) (i32.const 0) (global.get $a) (i32.const 1) (i32.const 1))
    (array.init_data $bytes $d (global.get $a) (i32.const 0) (i32.const 0) (i32.const 1))
    (array.init_elem $funcs $e (array.new_default $funcs (i32.const 1)) (i32.const 0) (i32.const 0) (i32.const 1))
    (drop (ref.test (ref $point) (local.get $r)))
    (drop (ref.cast (ref null $node) (local.get $r)))
    (drop (i31.get_s (ref.i31 (i32.const 1))))
    (drop (i31.get_u (global.get $i)))
    (drop (ref.eq (global.get $i) (ref.i31 (i32.const 1))))
    (drop (block $l (result (ref $leaf)) (drop (br_on_cast $l anyref (ref $leaf) (local.get $r))) (unreachable)))
    (drop (block $k (result anyref) (drop (br_on_cast_fail $k anyref (ref $leaf) (local.get $r))) (local.get $r)))
    (drop (any.convert_extern (ref.null extern)))
    (drop (extern.convert_any (local.get $r)))
    (i32.const 0))
  (data $d `ab`)
  (elem $e func $use))")

(defparameter *gc-bare-reference*
  (concatenate 'string
               "0061736d010000000130065f047f017e00780177005e78015e70014e0250005f016303004f01035f026303007f0060016e017f600263006e017f030201060625036400004101420241034104fb00000b640100410141024103fb0801030b6c004105fb1c0b090501010001000c01010aed0101ea010020004107fb0500002000fb0200011a2000fb0300021a2000fb0400031afb01031a41004104fb06011a4104fb07011a41004102fb0901001a41004101fb0a02001a2301fb0f1a230141004109fb0e0123014100fb0d011a23014100fb0c011a4101fb07024100fb0b021a2301410041014102fb100123014100230141014101fb1101012301410041004101fb1201004101fb0702410041004101fb1302002001fb14001a2001fb17031a4101fb1cfb1d1a2302fb1e1a23024101fb1cd31a0264042001fb1801006e041a000b1a026e2001fb1901006e041a20010b1ad06ffb1a1a2001fb1b1a41000b0b050101026162")
  "wasmtime 51.0.0 wat2wasm of *gc-wat*, custom sections stripped (wasm-tools strip --all).")

(defparameter *gc-names*
  "008301046e616d6501060100037573650209010002000170010172030901000200016c01016b0425060005706f696e7401056279746573020566756e637303046e6f646504046c656166050166070a030001670101610201690804010001650904010001640a1f030003000178010179020162030100046e657874040200046e657874010176"
  "The name section wat2wasm writes after *gc-bare-reference* for *gc-wat*.")

(defparameter *gc-field-names*
  "0a1f030003000178010179020162030100046e657874040200046e657874010176"
  "Subsection 10 of *gc-names*: field names of types 0 ($point), 3 ($node), 4 ($leaf).")

(defun gc-type (module name)
  "The type-def of MODULE named NAME (module-types, flattened)."
  (find name (module-types module) :key #'type-def-name :test #'equal))

(defun gc-fields (module name)
  (struct-type-fields (type-def-type (gc-type module name))))

(defun gc-use-body (module)
  (func-body (first (module-funcs module))))

(defun gc-ref (heap-type &optional (nullable t))
  (make-instance 'ref-type :nullable nullable :heap-type heap-type))

(defun gc-param (text)
  "The val-type of the first param of the first function of the module TEXT."
  (cdr (first (type-use-params (func-type-use (first-func text))))))

;;; Model

(deftest gc-struct-types
  (let* ((module (m *gc-wat*))
         (point (gc-type module "point"))
         (fields (gc-fields module "point")))
    (ok (typep (type-def-type point) 'struct-type) "a struct composite type")
    (ok (= 4 (length fields)))
    (ok (every (lambda (f) (typep f 'field-type)) fields))
    (ok (equal '("x" "y" "b" nil) (mapcar #'field-type-name fields)) "field names, NIL when none")
    (ok (equal '(t nil t nil) (mapcar (lambda (f) (and (field-type-mutable f) t)) fields)) "mutability")
    (ok (vt= (field-type-storage (first fields)) :i32))
    (ok (vt= (field-type-storage (second fields)) :i64))
    (ok (eq :i8 (field-type-storage (third fields))) "packed storage :i8")
    (ok (eq :i16 (field-type-storage (fourth fields))) "packed storage :i16"))
  (let ((fields (struct-type-fields
                 (type-def-type (first (module-types (m "(module (type (struct (field i32 i64 i8) (field) (field $z f32))))")))))))
    (ok (= 4 (length fields)) "(field t1 t2 t3) is three fields, (field) none")
    (ok (equal '(nil nil nil "z") (mapcar #'field-type-name fields)))
    (ok (eq :i8 (field-type-storage (third fields))))))

(deftest gc-array-types
  (let* ((module (m *gc-wat*))
         (bytes (type-def-type (gc-type module "bytes")))
         (funcs (type-def-type (gc-type module "funcs"))))
    (ok (typep bytes 'array-type))
    (ok (typep (array-type-field bytes) 'field-type) "one field-type")
    (ok (eq :i8 (field-type-storage (array-type-field bytes))))
    (ok (field-type-mutable (array-type-field bytes)))
    (ok (null (field-type-name (array-type-field bytes))))
    (ok (eq :func (ref-type-heap-type (field-type-storage (array-type-field funcs))))))
  (let ((a (type-def-type (first (module-types (m "(module (type (array i16)))"))))))
    (ok (eq :i16 (field-type-storage (array-type-field a))))
    (ok (not (field-type-mutable (array-type-field a))) "immutable"))
  (ok (typep (type-def-type (gc-type (m *gc-wat*) "f")) 'func-type) "function types stay func-type"))

(deftest gc-rec-groups
  (let* ((module (m *gc-wat*))
         (types (module-types module))
         (group (find-if (lambda (f) (typep f 'rec-group)) (module-fields module))))
    (ok (equal '("point" "bytes" "funcs" "node" "leaf" "f") (mapcar #'type-def-name types))
        "module-types: every type-def in index order, rec groups flattened")
    (ok (every (lambda (td) (typep td 'type-def)) types))
    (ok group "a written (rec ...) is a rec-group field")
    (when group
      (ok (equal '("node" "leaf") (mapcar #'type-def-name (rec-group-types group))))
      (ok (eq (gc-type module "node") (first (rec-group-types group))) "the same type-def nodes"))
    (ok (= 1 (count-if (lambda (f) (typep f 'rec-group)) (module-fields module))))
    (ok (= 4 (count-if (lambda (f) (typep f 'type-def)) (module-fields module)))
        "bare type-defs stay module fields"))
  (let ((module (m "(module (rec))")))
    (ok (null (module-types module)) "an empty rec group")
    (ok (typep (first (module-fields module)) 'rec-group))))

(deftest gc-subtyping-model
  (let ((module (m *gc-wat*)))
    (ok (eq t (type-def-final (gc-type module "point"))) "a plain (type ...) is final")
    (ok (null (type-def-supertypes (gc-type module "point"))))
    (ok (null (type-def-final (gc-type module "node"))) "(sub ...) is not final")
    (ok (null (type-def-supertypes (gc-type module "node"))))
    (ok (eq t (type-def-final (gc-type module "leaf"))) "(sub final ...)")
    (let ((supers (type-def-supertypes (gc-type module "leaf"))))
      (ok (= 1 (length supers)))
      (ok (typep (first supers) 'idx))
      (ok (eql 3 (idx-value (first supers))))
      (ok (equal "node" (idx-name (first supers))) "the name kept")))
  (ok (same-p "(module (type (sub final (struct))))" "(module (type (struct)))")
      "(sub final comptype) is the plain form")
  (ng (same-p "(module (type (sub (struct))))" "(module (type (struct)))")))

(defparameter *gc-heap-shorthands*
  '(("anyref" :any) ("eqref" :eq) ("i31ref" :i31) ("structref" :struct) ("arrayref" :array)
    ("nullref" :none) ("nullfuncref" :nofunc) ("nullexternref" :noextern) ("nullexnref" :noexn))
  "(shorthand heap-type) of the GC-era abstract reference types.")

(deftest gc-heap-types
  (loop for (short heap) in *gc-heap-shorthands*
        for r = (gc-param (format nil "(module (func (param ~A)))" short))
        for written = (gc-param (format nil "(module (func (param (ref null ~(~A~)))))" heap))
        for non-null = (gc-param (format nil "(module (func (param (ref ~(~A~)))))" heap))
        do (ok (and (typep r 'ref-type) (eq heap (ref-type-heap-type r)) (ref-type-nullable r))
               (format nil "~A: (ref null ~(~A~))" short heap))
           (ok (wasm-equal r written) (format nil "~A reads as (ref null ~(~A~))" short heap))
           (ok (and (typep non-null 'ref-type) (eq heap (ref-type-heap-type non-null))
                    (not (ref-type-nullable non-null)))
               (format nil "(ref ~(~A~))" heap)))
  (let ((r (gc-param "(module (type $s (struct)) (func (param (ref null $s))))")))
    (ok (equal "s" (idx-name (ref-type-heap-type r))) "a type index heap type as before")))

(deftest gc-instructions-model
  (let* ((module (m *gc-wat*))
         (body (gc-use-body module)))
    (flet ((args (op) (instruction-args (find-op op body))))
      (let ((set (args :struct.set)))
        (ok (equal "point" (idx-name (first set))) "struct.set (type-idx field-idx)")
        (ok (eql 0 (idx-value (second set))))
        (ok (equal "x" (idx-name (second set))) "a field idx keeps its $name"))
      (ok (equal '(1 "y") (let ((a (second (args :struct.get)))) (list (idx-value a) (idx-name a)))))
      (ok (eql 2 (idx-value (second (args :struct.get_s)))))
      (ok (equal '(3 nil) (let ((a (second (args :struct.get_u)))) (list (idx-value a) (idx-name a))))
          "a numeric field idx")
      (ok (equal "node" (idx-name (first (args :struct.new_default)))))
      (ok (= 1 (length (args :struct.new_default))))
      (ok (equal "bytes" (idx-name (first (args :array.new)))))
      (ok (equal '("bytes" "d") (mapcar #'idx-name (args :array.new_data))) "(type-idx data-idx)")
      (ok (equal '("funcs" "e") (mapcar #'idx-name (args :array.new_elem))) "(type-idx elem-idx)")
      (ok (equal '("bytes" "bytes") (mapcar #'idx-name (args :array.copy))) "(dst-type-idx src-type-idx)")
      (ok (equal '("bytes" "d") (mapcar #'idx-name (args :array.init_data))))
      (ok (equal '("funcs" "e") (mapcar #'idx-name (args :array.init_elem))))
      (ok (null (args :array.len)) "array.len ()")
      (ok (equal "bytes" (idx-name (first (args :array.fill)))))
      (ok (equal "bytes" (idx-name (first (args :array.get_u)))))
      (let ((test (first (args :ref.test))))
        (ok (typep test 'ref-type) "ref.test (ref-type)")
        (ok (and (typep test 'ref-type) (not (ref-type-nullable test))))
        (ok (and (typep test 'ref-type) (equal "point" (idx-name (ref-type-heap-type test))))))
      (let ((cast (first (args :ref.cast))))
        (ok (and (typep cast 'ref-type) (ref-type-nullable cast)) "ref.cast (ref null $node)"))
      (let ((br (args :br_on_cast)))
        (ok (= 3 (length br)) "br_on_cast (label-idx ref-type ref-type)")
        (ok (equal "l" (idx-name (first br))))
        (ok (wasm-equal (gc-ref :any) (second br)))
        (ok (and (typep (third br) 'ref-type) (equal "leaf" (idx-name (ref-type-heap-type (third br)))))))
      (ok (equal "k" (idx-name (first (args :br_on_cast_fail)))))
      (dolist (op '(:ref.i31 :i31.get_s :i31.get_u :ref.eq :any.convert_extern :extern.convert_any))
        (ok (find-op op body) (format nil "~(~A~) read" op))
        (ok (null (args op)) (format nil "~(~A~) has no args" op))))
    (let ((fixed (instruction-args (first (last (global-init (second (module-globals module))))))))
      (ok (equal "bytes" (idx-name (first fixed))) "array.new_fixed (type-idx n)")
      (ok (eql 3 (second fixed))))
    (ok (equal '(:i32.const :i64.const :i32.const :i32.const :struct.new)
               (ops (global-init (first (module-globals module)))))
        "constant expressions read flat"))
  (ok (same-p "(module (type $s (struct (field i32))) (func (param (ref $s)) (result i32) local.get 0 struct.get $s 0))"
              "(module (type $s (struct (field i32))) (func (param (ref $s)) (result i32) (struct.get $s 0 (local.get 0))))")
      "flat and folded forms read alike"))

(deftest gc-text-malformed
  (ok (syntax-error-of (m "(module (type (struct (field $x i32) (field $x i32))))")) "duplicate field")
  (ok (syntax-error-of (m "(module (func (param i8)))")) "i8 is a storage type, not a value type")
  (ok (syntax-error-of (m "(module (type (array)))")) "an array has one field"))

;;; Printer

(deftest gc-printer
  (dolist (style '(:folded :flat))
    (let ((text (printed *gc-wat* :style style)))
      (dolist (needle '("(type $point (struct (field $x (mut i32)) (field $y i64) (field $b (mut i8)) (field i16)))"
                        "(type $bytes (array (mut i8)))"
                        "(type $funcs (array (mut funcref)))"
                        "(rec (type $node (sub (struct (field $next (ref null $node)))))"
                        "(type $leaf (sub final $node (struct (field $next (ref null $node)) (field $v i32))))"
                        "(param $r anyref)" "(global $i i31ref"
                        "struct.set $point $x" "struct.get $point $y" "struct.get_s $point $b"
                        "struct.get_u $point 3" "struct.new_default $node" "struct.new $point"
                        "array.new_fixed $bytes 3" "array.new_data $bytes $d" "array.new_elem $funcs $e"
                        "array.copy $bytes $bytes" "array.init_data $bytes $d" "array.init_elem $funcs $e"
                        "array.len" "array.fill $bytes" "array.get_u $bytes"
                        "ref.test (ref $point)" "ref.cast (ref null $node)"
                        "br_on_cast $l anyref (ref $leaf)" "br_on_cast_fail $k anyref (ref $leaf)"
                        "ref.i31" "i31.get_s" "i31.get_u" "ref.eq" "any.convert_extern" "extern.convert_any"))
        (ok (contains needle text) (format nil "~(~A~): ~A" style needle)))))
  (loop for (short heap) in *gc-heap-shorthands*
        do (ok (contains (format nil "(param ~A)" short)
                         (printed (format nil "(module (func (param (ref null ~(~A~)))))" heap)))
               (format nil "(ref null ~(~A~)) prints as ~A" heap short))
           (ok (contains (format nil "(param (ref ~(~A~)))" heap)
                         (printed (format nil "(module (func (param (ref ~(~A~)))))" heap)))))
  (ok (contains "(type (sub (struct)))" (printed "(module (type (sub (struct))))")))
  (ok (contains "(type (sub 0 (struct (field i32))))"
                (printed "(module (type (sub (struct))) (type (sub 0 (struct (field i32)))))")))
  (ok (contains "(rec)" (printed "(module (rec))")) "an empty rec group prints")
  (let ((module (m *gc-wat*)))
    (ok (round-trip-p module :folded))
    (ok (round-trip-p module :flat)))
  (ok (round-trip-p (m "(module (type (struct (field i32 i64 i8) (field) (field $z f32))))") :folded)))

;;; Binary

(defun bare (module)
  (write-wasm module :names nil :comments nil))

(deftest gc-binary-types
  ;; (module (type (struct)) (type (struct (field i32) (field (mut i64)))) (type (array i8))
  ;;   (type (array (mut i16))) (type (func)))
  (ok (equalp (hex-octets "0061736d010000000112055f005f027f007e015e78005e7701600000")
              (bare (m "(module (type (struct)) (type (struct (field i32) (field (mut i64)))) (type (array i8)) (type (array (mut i16))) (type (func)))")))
      "0x5F struct, 0x5E array, 0x60 func; storage 0x78 i8 / 0x77 i16; mutability 0x00 / 0x01")
  ;; rec group 0x4E, sub 0x50, sub final 0x4F; a final type with no supertypes is the bare form
  (ok (equalp (hex-octets "0061736d01000000011c054e025f005e7f0050005f005001025f017f004f01025f017f005f00")
              (bare (m "(module (rec (type (struct)) (type (array i32))) (type (sub (struct))) (type (sub 2 (struct (field i32)))) (type (sub final 2 (struct (field i32)))) (type (sub final (struct))))")))
      "0x4E rec group, 0x50 sub, 0x4F sub final")
  (ok (equalp (hex-octets "0061736d01000000010d0160096e6d6c6b6a7173727400")
              (bare (m "(module (type (func (param anyref eqref i31ref structref arrayref nullref nullfuncref nullexternref nullexnref))))")))
      "abstract heap types 0x6E 0x6D 0x6C 0x6B 0x6A 0x71 0x73 0x72 0x74")
  (ok (equalp (hex-octets "0061736d010000000116016009646e646d646c646b646a647164736472647400")
              (bare (m "(module (type (func (param (ref any) (ref eq) (ref i31) (ref struct) (ref array) (ref none) (ref nofunc) (ref noextern) (ref noexn)))))")))
      "non-null: 0x64 heaptype"))

(deftest gc-binary-instructions
  ;; every 0xFB instruction but the segment ones, ref.eq 0xD3
  (ok (equalp (hex-octets "0061736d010000000111035f017f005e78016004630063016e6f00030201020a9f01019c01004101fb00001afb01001a2000fb0200001a41004101fb06011a4101fb07011a41004101fb0801021a20014100fb0c011a20014100fb0d011a200141004100fb0e012001fb0f1a2001410041004100fb100120014100200141004100fb1101012002fb14001a2002fb15001a2002fb16001a2002fb17001a2003fb1a1a2002fb1b1a4100fb1c1a4100fb1cfb1d1a4100fb1cfb1e1ad06dd06dd31a0b")
              (bare (m "(module (type $s (struct (field i32))) (type $a (array (mut i8)))
  (func (param (ref null $s)) (param (ref null $a)) (param anyref) (param externref)
    (drop (struct.new $s (i32.const 1)))
    (drop (struct.new_default $s))
    (drop (struct.get $s 0 (local.get 0)))
    (drop (array.new $a (i32.const 0) (i32.const 1)))
    (drop (array.new_default $a (i32.const 1)))
    (drop (array.new_fixed $a 2 (i32.const 0) (i32.const 1)))
    (drop (array.get_s $a (local.get 1) (i32.const 0)))
    (drop (array.get_u $a (local.get 1) (i32.const 0)))
    (array.set $a (local.get 1) (i32.const 0) (i32.const 0))
    (drop (array.len (local.get 1)))
    (array.fill $a (local.get 1) (i32.const 0) (i32.const 0) (i32.const 0))
    (array.copy $a $a (local.get 1) (i32.const 0) (local.get 1) (i32.const 0) (i32.const 0))
    (drop (ref.test (ref $s) (local.get 2)))
    (drop (ref.test (ref null $s) (local.get 2)))
    (drop (ref.cast (ref $s) (local.get 2)))
    (drop (ref.cast (ref null $s) (local.get 2)))
    (drop (any.convert_extern (local.get 3)))
    (drop (extern.convert_any (local.get 2)))
    (drop (ref.i31 (i32.const 0)))
    (drop (i31.get_s (ref.i31 (i32.const 0))))
    (drop (i31.get_u (ref.i31 (i32.const 0))))
    (drop (ref.eq (ref.null eq) (ref.null eq)))))")))
      "prefix 0xFB with the spec's u32 opcodes")
  (let ((octets (bare (m *gc-wat*))))
    (ok (equalp (hex-octets *gc-bare-reference*) octets) "*gc-wat* as the wat crate encodes it")
    (ok (contains-octets (hex-octets "fb1801006e04") octets) "br_on_cast: castflags 0x01, label, heap types")
    (ok (contains-octets (hex-octets "fb1901006e04") octets) "br_on_cast_fail")
    (ok (contains-octets (hex-octets "fb0801030b") octets) "array.new_fixed typeidx n in a global")
    (ok (contains-octets (hex-octets "0c0101") octets) "a data count section for array.new_data / array.init_data")))

(deftest gc-binary-read
  (let ((module (read-wasm (hex-octets (concatenate 'string *gc-bare-reference* *gc-names*)))))
    (ok (= 7 (length (module-types module))) "the reference reads")
    (ok (= 1 (count-if (lambda (f) (typep f 'rec-group)) (module-fields module))) "its rec group")
    (ok (equal '("point" "bytes" "funcs" "node" "leaf" "f" nil) (mapcar #'type-def-name (module-types module))))
    (ok (equal '("x" "y" "b" nil) (mapcar #'field-type-name (gc-fields module "point")))
        "field names from subsection 10")
    (ok (equal '("next" "v") (mapcar #'field-type-name (gc-fields module "leaf"))))
    (ok (eq :i8 (field-type-storage (third (gc-fields module "point")))))
    (ok (null (type-def-final (gc-type module "node"))))
    (ok (eql 3 (idx-value (first (type-def-supertypes (gc-type module "leaf"))))))
    (ok (null (validation-message module)) "and validates"))
  (let ((module (m *gc-wat*)))
    (ok (wasm-equal (read-wasm (write-wasm module)) (module-binary-form module)) "binary round trip")
    (ok (wasm-equal (read-wasm (bare module)) (module-binary-form (read-wasm (bare module))))
        "reads stably without names"))
  (let ((module (read-wasm (hex-octets "0061736d010000000103014e00"))))
    (ok (typep (first (module-fields module)) 'rec-group) "an empty rec group")
    (ok (null (module-types module)))))

(deftest gc-binary-errors
  (ok (binary-error-of (read-wasm (hex-octets "0061736d010000000104015e7802")))
      "mutability byte other than 0x00 / 0x01")
  (ok (binary-error-of (read-wasm (hex-octets "0061736d0100000001050160017800")))
      "i8 is not a value type")
  (ok (not (eq :accepted
               (outcome-octets
                (lambda ()
                  (let ((module (read-wasm (hex-octets "0061736d01000000010f0350005f0050005f00500200015f00"))))
                    (when (null (validation-message module)) :accepted))))))
      "two supertypes are refused (reading or validating)"))

(deftest gc-field-names
  (let ((octets (write-wasm (m "(module (type $s (struct (field $x i32) (field $y (mut f32)))) (type $t (struct (field i32) (field $z i64))))")
                            :comments nil)))
    ;; wat2wasm: type names (subsection 4), then field names (subsection 10)
    (ok (contains-octets (hex-octets "0a0e020002000178010179010101017a") octets)
        "field names: subsection 10, a name map per type, only named fields")
    (ok (contains-octets (hex-octets "0407020001730101740a") octets) "type names, then field names"))
  (ok (contains-octets (hex-octets *gc-field-names*) (write-wasm (m *gc-wat*) :comments nil))
      "field names of types inside a rec group"))

;;; Validation

(defun gc-msg (text)
  (validation-message (m text)))

(deftest gc-validation-valid
  (ok (null (gc-msg *gc-wat*)) "the whole example")
  (dolist (text '("(module (type $s (struct (field $x i32) (field $y i64))) (func (param (ref $s)) (result i64) (struct.get $s $y (local.get 0))))"
                  "(module (type $s (struct (field i8))) (func (param (ref $s)) (result i32) (struct.get_u $s 0 (local.get 0))))"
                  "(module (type (func (param i32))) (type $s (struct (field (mut i16)))) (func (param (ref $s)) (struct.set $s 0 (local.get 0) (i32.const 70000))))"
                  "(module (type $a (array i32)) (func (param (ref $a)) (result i32) (array.len (local.get 0))))"
                  "(module (func (param (ref null array)) (result i32) (array.len (local.get 0))))"
                  "(module (type $a (array (mut i8))) (data $d `x`) (func (param (ref $a)) (array.init_data $a $d (local.get 0) (i32.const 0) (i32.const 0) (i32.const 1))))"
                  "(module (type $a (array (mut i32))) (func (param (ref $a)) (array.copy $a $a (local.get 0) (i32.const 0) (local.get 0) (i32.const 0) (i32.const 1))))"
                  "(module (type $s (struct)) (func (param anyref) (result (ref $s)) (ref.cast (ref $s) (local.get 0))))"
                  "(module (type $s (struct)) (func (param anyref) (result i32) (ref.test (ref null $s) (local.get 0))))"
                  "(module (type $f (func)) (func (param (ref null $f)) (drop (ref.test (ref $f) (local.get 0)))))"
                  "(module (type $s (struct)) (func (param (ref any)) (drop (block (result (ref $s)) (br_on_cast 0 (ref any) (ref $s) (local.get 0)) (unreachable)))))"
                  "(module (type $s (struct)) (func (param anyref) (drop (block (result anyref) (br_on_cast 0 anyref (ref null $s) (local.get 0))))))"
                  "(module (func (result i32) (ref.eq (ref.null none) (ref.null i31))))"
                  "(module (type $s (struct (field i32))) (func (param (ref $s)) (drop (struct.get $s 0 (local.get 0)))))"))
    (ok (null (gc-msg text)) text)))

(deftest gc-validation-subtyping
  (flet ((valid (text) (ok (null (gc-msg text)) text))
         (refused-as-mismatch (text) (ok (equal "type mismatch" (gc-msg text)) text)))
    ;; abstract heap types
    (valid "(module (type $s (struct)) (func (param (ref $s)) (result eqref) (local.get 0)))")
    (valid "(module (type $s (struct)) (func (param (ref $s)) (result (ref struct)) (local.get 0)))")
    (valid "(module (func (param i31ref) (result eqref) (local.get 0)))")
    (valid "(module (func (param nullref) (result (ref null i31)) (local.get 0)))")
    (valid "(module (func (param nullfuncref) (result funcref) (local.get 0)))")
    (refused-as-mismatch "(module (type $a (array i8)) (func (param (ref $a)) (result (ref struct)) (local.get 0)))")
    (refused-as-mismatch "(module (func (param anyref) (result eqref) (local.get 0)))")
    (refused-as-mismatch "(module (func (param externref) (result anyref) (local.get 0)))")
    (refused-as-mismatch "(module (type $s (struct)) (func (param (ref null struct)) (result (ref null $s)) (local.get 0)))")
    ;; declared supertypes, transitively
    (valid "(module (type $a (sub (struct))) (type $b (sub $a (struct (field i32)))) (func (param (ref $b)) (result (ref $a)) (local.get 0)))")
    (valid "(module (type $t (sub (struct))) (type $u (sub $t (struct))) (type $v (sub $u (struct))) (func (param (ref $v)) (result (ref $t)) (local.get 0)))")
    (refused-as-mismatch "(module (type $a (sub (struct))) (type $b (sub $a (struct (field i32)))) (func (param (ref $a)) (result (ref $b)) (local.get 0)))")
    (valid "(module (type $f1 (sub (func))) (type $f2 (sub $f1 (func))) (func $g (type $f2)) (elem declare func $g) (func (result (ref $f1)) (ref.func $g)))")
    (refused-as-mismatch "(module (type $f1 (sub (func))) (type $f2 (func)) (func $g (type $f2)) (elem declare func $g) (func (result (ref $f1)) (ref.func $g)))")
    ;; width subtyping and field rules
    (valid "(module (type $a (sub (struct (field i32)))) (type $b (sub $a (struct (field i32) (field f32)))))")
    (ok (equal "sub type 1 has final super type 0" (gc-msg "(module (type $a (sub final (struct))) (type $b (sub $a (struct))))"))
        "a final supertype")
    (ok (equal "sub type 1 does not match super type 0"
               (gc-msg "(module (type $a (sub (struct (field i32)))) (type $b (sub $a (struct (field i64)))))"))
        "field storage")
    (ok (equal "sub type 1 does not match super type 0"
               (gc-msg "(module (type $a (sub (struct (field (mut i32))))) (type $b (sub $a (struct (field i32)))))"))
        "field mutability")
    (ok (starts-with "sub type" (gc-msg "(module (type $a (sub (struct))) (type $b (sub $a (func))))"))
        "composite kinds")))

(deftest gc-validation-iso-recursive
  (flet ((valid (text why) (ok (null (gc-msg text)) why))
         (refused-as-mismatch (text why) (ok (equal "type mismatch" (gc-msg text)) why)))
    (valid "(module (type $a (struct)) (type $b (struct)) (func (param (ref $a)) (result (ref $b)) (local.get 0)))"
           "identical singleton groups are one type")
    (valid "(module (rec (type $a (struct (field (ref null $b)))) (type $b (struct (field (ref null $a))))) (rec (type $c (struct (field (ref null $d)))) (type $d (struct (field (ref null $c))))) (func (param (ref $a)) (result (ref $c)) (local.get 0)))"
           "structurally equal rec groups, same position: equal")
    (refused-as-mismatch "(module (rec (type $a (struct)) (type $b (struct (field i32)))) (rec (type $c (struct)) (type $d (struct (field i64)))) (func (param (ref $a)) (result (ref $c)) (local.get 0)))"
              "groups that differ elsewhere: different types")
    (refused-as-mismatch "(module (type $a (struct)) (rec (type $b (struct)) (type (func))) (func (param (ref $a)) (result (ref $b)) (local.get 0)))"
              "a singleton is not a member of a larger group")
    (valid "(module (rec (type $t (sub (struct))) (type $u (sub $t (struct (field (ref null $u)))))) (rec (type $t2 (sub (struct))) (type $u2 (sub $t2 (struct (field (ref null $u2)))))) (func (param (ref $u)) (result (ref $t2)) (local.get 0)))"
           "subtyping through an equivalent group")))

(deftest gc-validation-instructions
  (flet ((is (expected text) (ok (equal expected (gc-msg text)) (format nil "~A: ~A" expected text))))
    (is "field is unpacked" "(module (type $s (struct (field i32))) (func (param (ref $s)) (drop (struct.get_s $s 0 (local.get 0)))))")
    (is "field is packed" "(module (type $s (struct (field i8))) (func (param (ref $s)) (drop (struct.get $s 0 (local.get 0)))))")
    (is "array is packed" "(module (type $a (array i8)) (func (param (ref $a)) (result i32) (array.get $a (local.get 0) (i32.const 0))))")
    (is "array is unpacked" "(module (type $a (array i32)) (func (param (ref $a)) (result i32) (array.get_s $a (local.get 0) (i32.const 0))))")
    (is "field is immutable" "(module (type $s (struct (field i32))) (func (param (ref $s)) (struct.set $s 0 (local.get 0) (i32.const 1))))")
    (is "array is immutable" "(module (type $a (array i32)) (func (param (ref $a)) (array.set $a (local.get 0) (i32.const 0) (i32.const 1))))")
    (is "array is immutable" "(module (type $a (array i32)) (func (param (ref $a)) (array.fill $a (local.get 0) (i32.const 0) (i32.const 0) (i32.const 1))))")
    (is "field type is not defaultable" "(module (type $s (struct (field (ref any)))) (func (drop (struct.new_default $s))))")
    (is "array type is not defaultable" "(module (type $a (array (ref any))) (func (drop (array.new_default $a (i32.const 1)))))")
    (is "array types do not match" "(module (type $a (array (mut i32))) (type $b (array (mut i64))) (func (param (ref $a)) (param (ref $b)) (array.copy $a $b (local.get 0) (i32.const 0) (local.get 1) (i32.const 0) (i32.const 1))))")
    (is "array type is not numeric or vector" "(module (type $a (array (mut anyref))) (data $d `x`) (func (param (ref $a)) (array.init_data $a $d (local.get 0) (i32.const 0) (i32.const 0) (i32.const 1))))")
    (is "unknown type" "(module (func (drop (struct.new 9))))")
    (ok (starts-with "unknown field" (gc-msg "(module (type $s (struct (field i32))) (func (param (ref $s)) (result i32) (struct.get $s 5 (local.get 0))))")))
    (is "type mismatch" "(module (type $s (struct)) (func (param anyref) (result (ref $s)) (ref.cast (ref null $s) (local.get 0))))")
    (is "type mismatch" "(module (func (param funcref) (drop (ref.cast (ref struct) (local.get 0)))))")
    (is "type mismatch" "(module (func (param anyref) (drop (ref.test (ref func) (local.get 0)))))")
    (is "type mismatch" "(module (type $s (struct)) (func (param (ref func)) (drop (block (result (ref $s)) (br_on_cast 0 (ref func) (ref $s) (local.get 0)) (unreachable)))))")
    (is "type mismatch" "(module (type $s (struct)) (func (param (ref null $s)) (drop (block (result (ref null $s)) (br_on_cast 0 anyref (ref null $s) (local.get 0))))))")
    (is "type mismatch" "(module (func (param anyref) (result i32) (ref.eq (local.get 0) (local.get 0))))")
    (is "type mismatch" "(module (func (param anyref) (result i32) (i31.get_s (local.get 0))))")))

(deftest gc-validation-constant-expressions
  (flet ((valid (text) (ok (null (gc-msg text)) text))
         (is (expected text) (ok (equal expected (gc-msg text)) (format nil "~A: ~A" expected text))))
    (valid "(module (type $s (struct (field i32))) (global (ref $s) (struct.new $s (i32.add (i32.const 1) (i32.const 2)))) (global anyref (any.convert_extern (ref.null extern))) (global externref (extern.convert_any (ref.null any))) (global i64 (i64.mul (i64.const 2) (i64.const 3))))")
    (valid "(module (type $b (array i8)) (global (ref $b) (array.new $b (i32.const 0) (i32.const 1))) (global (ref $b) (array.new_default $b (i32.const 1))))")
    (valid "(module (type $a (array i32)) (global (ref $a) (array.new_fixed $a 2 (i32.const 1) (i32.const 2))) (global (ref i31) (ref.i31 (i32.const 3))))")
    (is "constant expression required" "(module (type $s (struct (field i32))) (global (ref $s) (struct.new $s (i32.div_s (i32.const 1) (i32.const 1)))))")
    (is "constant expression required" "(module (type $b (array i8)) (data $d `abc`) (global (ref $b) (array.new_data $b $d (i32.const 0) (i32.const 1))))")
    (is "constant expression required" "(module (type $s (struct (field i32))) (global (mut i32) (i32.const 0)) (global (ref $s) (struct.new $s (global.get 0))))")
    (is "type mismatch" "(module (type $s (struct (field i32))) (global (ref $s) (struct.new $s (ref.i31 (i32.const 1)))))")))

;;; .wast result patterns and host references

(deftest gc-wast-patterns
  (let ((commands (read-wast (w "(module (func (export `f`) (param anyref) (result anyref) (local.get 0)))
(assert_return (invoke `f` (ref.host 1)) (ref.host 1))
(assert_return (invoke `f` (ref.null any)) (ref.null))
(assert_return (invoke `f` (ref.host 2)) (ref.i31))
(assert_return (invoke `f` (ref.host 2)) (ref.struct))
(assert_return (invoke `f` (ref.host 2)) (ref.array))
(assert_return (invoke `f` (ref.host 2)) (ref.eq))
(assert_return (invoke `f` (ref.extern 2)) (ref.extern))
(assert_trap (invoke `f` (ref.null none)) `null structure reference`)"))))
    (ok (= 9 (length commands)) "every GC result pattern reads")
    (ok (equal '(:ref.host) (ops (wast-action-args (wast-command-action (second commands))))) "(ref.host N) argument")
    (ok (equal '(1) (instruction-args (first (wast-action-args (wast-command-action (second commands)))))))
    (ok (equal '(:ref.i31 :ref.struct :ref.array :ref.eq :ref.extern)
               (mapcar (lambda (c) (instruction-op (first (wast-command-expected c))))
                       (subseq commands 3 8)))
        "result patterns by op")
    (ok (null (instruction-args (first (wast-command-expected (nth 7 commands))))) "(ref.extern) with no number")))
