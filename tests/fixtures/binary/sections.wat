;; Every standard section: types, imports of each kind, functions, tables,
;; memory, globals, exports of each kind, start, elements, data count, code
;; and data.
(module $sections
  (type $void (func))
  (type $binop (func (param i32 i32) (result i32)))
  (import "env" "add" (func $add (type $binop)))
  (import "env" "table" (table $itab 1 10 funcref))
  (import "env" "memory" (memory $mem 1))
  (import "env" "counter" (global $counter (mut i64)))
  (import "env" "flag" (global $flag i32))
  (func $init (type $void)
    (global.set $counter (i64.const 0)))
  (func $twice (param $x i32) (result i32)
    (call $add (local.get $x) (local.get $x)))
  (table $tab 2 funcref)
  (global $limit i32 (i32.const 100))
  (global $total (mut f64) (f64.const 0))
  (global $copy i32 (global.get $flag))
  (export "twice" (func $twice))
  (export "table" (table $tab))
  (export "memory" (memory $mem))
  (export "limit" (global $limit))
  (start $init)
  (elem (table $tab) (i32.const 0) func $init $twice)
  (data (i32.const 16) "hello")
  (data $passive "world")
  (func $drop_passive
    (data.drop $passive)))
