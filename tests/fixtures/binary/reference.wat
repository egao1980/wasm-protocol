;; Reference and table instructions (0xFC 12-17), ref.null of both heap
;; types, ref.func with its declaration, several tables.
(module
  (table $funcs 4 funcref)
  (table $things 2 8 externref)
  (elem $declared declare func $f)
  (elem $passive func $f $f)
  (func $f (param $x externref) (result i32)
    (ref.is_null (local.get $x)))
  (func $tables
    (table.set $funcs (i32.const 0) (ref.func $f))
    (table.set $things (i32.const 1) (ref.null extern))
    (drop (table.get $funcs (i32.const 0)))
    (drop (table.size $things))
    (drop (table.grow $funcs (ref.null func) (i32.const 1)))
    (table.fill $things (i32.const 0) (ref.null extern) (i32.const 2))
    (table.copy $funcs $funcs (i32.const 0) (i32.const 1) (i32.const 1))
    (table.init $funcs $passive (i32.const 0) (i32.const 0) (i32.const 2))
    (elem.drop $passive)
    (drop (ref.is_null (ref.null func)))))
