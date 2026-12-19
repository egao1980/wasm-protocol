(in-package #:wasm-protocol/tests)

;;; WebAssembly 3.0 outside slices 1-6 (wasm-protocol#44): extended constant
;;; expressions, quoted identifiers, annotations, u64 limits. The wg-3.0 files
;;; (global.wast, data.wast, elem.wast, id.wast, annotations.wast, memory.wast)
;;; are the acceptance tests; these are small examples of each rule.

(deftest extended-constants
  (ok (null (validation-message
             (m "(module (global $a i32 (i32.const 8))
  (global $b i32 (i32.add (global.get $a) (i32.mul (i32.const 2) (i32.const 3)))))")))
      "a global's init reads an earlier global, with add and mul")
  (ok (starts-with "unknown global"
                   (validation-message (m "(module (global $b i32 (global.get $a)) (global $a i32 (i32.const 0)))")))
      "but not a later one")
  (ok (equal "constant expression required"
             (validation-message (m "(module (global $a (mut i32) (i32.const 0)) (global i32 (global.get $a)))")))
      "nor a mutable one")
  (ok (null (validation-message
             (m "(module (memory 1) (global $o i32 (i32.const 4)) (data (i32.sub (global.get $o) (i32.const 1)) `x`))")))
      "a data offset reads any immutable global")
  (ok (starts-with "unknown global"
                   (validation-message (m "(module (global $g funcref (ref.null func)) (table 1 funcref (global.get $g)))")))
      "a table's init sees only imported globals")
  (ok (equal "immutable global"
             (validation-message (m "(module (global i32 (i32.const 0)) (func (global.set 0 (i32.const 1))))")))))

(deftest quoted-identifiers
  (let ((module (m "(module (func $\"a b\") (func (call $\"a b\")) (func $\"fh\") (func (call $fh)))")))
    (ok (equal "a b" (func-name (first (module-funcs module)))))
    (ok (equal "fh" (func-name (third (module-funcs module)))) "$\"fh\" is $fh")
    (ok (search "$\"a b\"" (write-wat module)) "printed quoted")
    (ok (wasm-equal (read-wat (write-wat module)) module)))
  (ok (syntax-error-of (m "(module (func $\"\"))")) "empty identifier"))

(deftest annotations
  (let ((module (m "((@a) module (@b x (y) `z`) (func (@c) (export `f`) (result i32) (i32.const 1)))")))
    (ok (= 1 (length (module-funcs module))) "annotations are dropped"))
  (ok (null (module-fields (m "(@a)"))) "only annotations: the empty module")
  (ok (syntax-error-of (m "(module (@ x))")) "empty annotation id")
  (ok (syntax-error-of (m "(module (@a \"x\")")) "unclosed annotation")
  (ok (= 1 (length (module-customs (m "(module (@custom `c` `ab`))"))))
      "(@custom ...) is still a custom section"))

(deftest u64-limits-in-text
  (ok (equal "memory size" (subseq (validation-message (m "(module (memory 0x1_0000_0000))")) 0 11))
      "an i32 memory past 2^32 pages reads, then is invalid")
  (ok (null (validation-message (m "(module (memory 1) (func (drop (i32.load align=4 (i32.const 0)))))"))))
  (ok (equal "alignment must not be larger than natural"
             (validation-message (m "(module (memory 1) (func (drop (i32.load align=0x8000_0000_0000_0000 (i32.const 0)))))")))))
