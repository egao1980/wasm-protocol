;; Hand-written script for the conformance runner tests (slice 4). It runs on
;; the test engine of tests/test-engine.lisp. Every command whose first line
;; ends in the expect-fail marker comment must be reported as a failure; every
;; other one passes. "mul" uses an instruction the test engine does not have: a Lisp
;; error inside the engine, recorded as a failure of that command only.

(module $m
  (import "spectest" "global_i32" (global $g666 i32))
  (import "spectest" "print_i32" (func $print (param i32)))
  (global $count (export "count") (mut i32) (i32.const 0))
  (memory (export "mem") 1)
  (data (i32.const 0) "\2a\00\00\00")
  (func (export "add") (param i32 i32) (result i32)
    (i32.add (local.get 0) (local.get 1)))
  (func (export "div") (param i32 i32) (result i32)
    (i32.div_s (local.get 0) (local.get 1)))
  (func (export "load") (param i32) (result i32)
    (i32.load (local.get 0)))
  (func (export "g666") (result i32) (global.get $g666))
  (func (export "bump")
    (global.set $count (i32.add (global.get $count) (i32.const 1))))
  (func (export "print") (param i32) (call $print (local.get 0)))
  (func (export "id32") (param f32) (result f32) (local.get 0))
  (func (export "id64") (param f64) (result f64) (local.get 0))
  (func (export "idext") (param externref) (result externref) (local.get 0))
  (func (export "nullfunc") (result funcref) (ref.null func))
  (func (export "boom") unreachable)
  (func $runaway (export "runaway") (call $runaway))
  (func (export "mul") (param i32 i32) (result i32)
    (i32.mul (local.get 0) (local.get 1)))
)

(assert_return (invoke "add" (i32.const 1) (i32.const 2)) (i32.const 3))
(assert_return (invoke "add" (i32.const -1) (i32.const 0)) (i32.const 0xffffffff))
(assert_return (invoke "add" (i32.const 1) (i32.const 1)) (i32.const 3)) ;; expect-fail
(assert_return (invoke "load" (i32.const 0)) (i32.const 42))
(assert_return (invoke "g666") (i32.const 666))
(invoke "bump")
(assert_return (get "count") (i32.const 1))
(assert_return (invoke "print" (i32.const 7)))
(assert_return (invoke "id32" (f32.const nan)) (f32.const nan:canonical))
(assert_return (invoke "id32" (f32.const nan:0x400001)) (f32.const nan:arithmetic))
(assert_return (invoke "id32" (f32.const nan:0x400001)) (f32.const nan:canonical)) ;; expect-fail
(assert_return (invoke "id32" (f32.const nan:0x200000)) (f32.const nan:arithmetic)) ;; expect-fail
(assert_return (invoke "id64" (f64.const -0x1p-1074)) (f64.const -0x1p-1074))
(assert_return (invoke "id64" (f64.const -nan)) (f64.const nan:canonical))
(assert_return (invoke "id64" (f64.const 0)) (f64.const -0)) ;; expect-fail
(assert_return (invoke "idext" (ref.extern 1)) (ref.extern 1))
(assert_return (invoke "idext" (ref.null extern)) (ref.null extern))
(assert_return (invoke "nullfunc") (ref.null func))
(assert_return (invoke "mul" (i32.const 2) (i32.const 3)) (i32.const 6)) ;; expect-fail
(assert_return (invoke "nosuch")) ;; expect-fail

(assert_trap (invoke "div" (i32.const 1) (i32.const 0)) "integer divide by zero")
(assert_trap (invoke "div" (i32.const 0x80000000) (i32.const -1)) "integer overflow")
(assert_trap (invoke "load" (i32.const 65533)) "out of bounds memory access")
(assert_trap (invoke "boom") "unreachable")
(assert_trap (invoke "div" (i32.const 1) (i32.const 0)) "integer overflow") ;; expect-fail
(assert_trap (invoke "add" (i32.const 1) (i32.const 0)) "unreachable") ;; expect-fail

(assert_exhaustion (invoke "runaway") "call stack exhausted")
(assert_exhaustion (invoke "boom") "call stack exhausted") ;; expect-fail

(assert_malformed (module quote "(func") "unexpected end")
(assert_malformed (module binary "\00asm\02\00\00\00") "unknown binary version")
(assert_malformed (module quote "(module)") "unexpected token") ;; expect-fail

(assert_invalid (module (func (result i32) (i64.const 1))) "type mismatch")
(assert_invalid (module (func (result i32) (i32.const 1))) "type mismatch") ;; expect-fail
(assert_invalid (module (func (result i32) (i64.const 1))) "unknown function") ;; expect-fail

(module $n (func (export "seven") (result i32) (i32.const 7)))
(register "n" $n)
(module
  (import "n" "seven" (func $s (result i32)))
  (func (export "eight") (result i32) (i32.add (call $s) (i32.const 1))))
(assert_return (invoke "eight") (i32.const 8))
(assert_return (invoke $n "seven") (i32.const 7))

(assert_unlinkable (module (import "n" "nosuch" (func))) "unknown import")
(assert_unlinkable (module (import "n" "seven" (func (param i32)))) "incompatible import type")
(assert_unlinkable (module (import "n" "seven" (func (result i32)))) "unknown import") ;; expect-fail

(assert_trap (module (memory 1) (data (i32.const 65536) "a")) "out of bounds memory access")
(assert_trap (module (memory 1)) "out of bounds memory access") ;; expect-fail

(assert_uninstantiable (module (func $s unreachable) (start $s)) "unreachable")
(assert_uninstantiable (module (func $s) (start $s)) "unreachable") ;; expect-fail

(module (table 1 funcref) (elem (i32.const 0) $f) (func $f)) ;; expect-fail
(invoke "eight") ;; expect-fail
