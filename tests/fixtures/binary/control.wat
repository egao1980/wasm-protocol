;; Control instructions: block, loop, if/else with labels and block types
;; (empty, one result, multi-value through implicit types, explicit type
;; index), branches, br_table, return, calls, call_indirect, select.
(module
  (type $pair (func (param i32) (result i32 i32)))
  (table 1 funcref)
  (func $id (param i32) (result i32) (local.get 0))
  (func $control (param $n i32) (result i32)
    (block $done
      (loop $again
        (br_if $done (i32.eqz (local.get $n)))
        (local.set $n (i32.sub (local.get $n) (i32.const 1)))
        (br $again)))
    (if (i32.eqz (local.get $n)) (then (return (i32.const 0))))
    (block $outer (result i32)
      (block $a
        (block $b
          (br_table $a $b $a (local.get $n)))
        (br $outer (i32.const 1)))
      (i32.const 2))
    (if (result i32) (local.get $n)
      (then (i32.const 3))
      (else (i32.const 4)))
    (i32.add)
    (if (local.get $n) (then nop))
    (block (param i32) (result i32 i64)
      (i64.const 5))
    (drop)
    (block (type $pair) (i32.const 6))
    (drop)
    (call $id)
    (call_indirect (param i32) (result i32) (i32.const 0))
    (select (i32.const 1) (local.get $n))
    (select (result f64) (f64.const 1) (f64.const 2) (local.get $n))
    (drop)
    (nop))
  (func $trap (unreachable))
  (func $empty (return)))
