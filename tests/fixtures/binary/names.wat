;; Names in every name subsection: module, functions (imported too), locals
;; (parameters of imports too), labels (unnamed ones in between), types,
;; tables, memories, globals, elements, data, and type parameter names.
(module $names
  (type $sig (func (param $left i32) (param $right i32) (result i32)))
  (import "env" "log" (func $log (param $message i32)))
  (func $body (type $sig) (param $p i32) (param $q i32) (result i32) (local $tmp i64) (local i32) (local $last f32)
    (block $outer
      (loop
        (block $inner nop))
      (if $choose (local.get $p) (then (call $log (local.get $q))) (else nop)))
    (local.get $p))
  (func $unnamed_locals (param i32) (local i64))
  (table $tbl 1 funcref)
  (memory $mem 1)
  (global $glob i32 (i32.const 0))
  (elem $seg (i32.const 0) func $body)
  (data $bytes (i32.const 0) "x"))
