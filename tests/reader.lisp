(in-package #:wasm-protocol/tests)

(deftest nodes-keep-their-position
  (flet ((at (node) (multiple-value-list (node-position node))))
    (let* ((mod (read-wat (format nil "(module~%  (rec (type $a (func))~%       (type $b (func)))~%  (func (export \"f\")~%    i32.const 1~%    (drop (i32.const 2))~%    drop))")))
           (fields (module-fields mod))
           (body (func-body (first (module-funcs mod)))))
      (ok (equal '(1 1) (at mod)))
      (ok (equal '(2 3) (at (first fields))))
      (ok (equal '((2 8) (3 8)) (mapcar #'at (rec-group-types (first fields)))) "types of a rec group")
      (ok (equal '((4 3) (4 3)) (mapcar #'at (rest fields))) "the inline export is written in the func")
      (ok (equal '((5 5) (6 11) (6 5) (7 5)) (mapcar #'at body)) "the ( of a folded instruction")
      (ok (wasm-equal mod (read-wat (write-wat mod))) "no part of WASM-EQUAL")
      (ok (equal '(nil nil) (at (first (module-fields (read-wasm (write-wasm mod)))))) "none in a binary"))
    (ok (equal '(nil nil) (at (first (read-wat-forms '((nop)))))) "none in forms")
    (ok (equal '(1 2) (at (first (read-wat-input " nop")))) "REPL input")))

(deftest folded-equals-flat
  (ok (same-p "(module (func (result i32) (i32.add (i32.const 1) (i32.const 2))))"
              "(module (func (result i32) i32.const 1 i32.const 2 i32.add))"))
  (ok (equal '(:i32.const :i32.const :i32.add)
             (body-ops "(module (func (result i32) (i32.add (i32.const 1) (i32.const 2))))")))
  (ok (same-p "(module (func (if (i32.const 1) (then nop) (else unreachable))))"
              "(module (func i32.const 1 if nop else unreachable end))"))
  (ok (same-p "(module (func (block $l (br $l))))"
              "(module (func block $l br $l end $l))"))
  (ok (same-p "(module (func (loop $l (br $l))))"
              "(module (func loop $l br $l end))"))
  (ok (same-p "(module (func (if $l (i32.const 1) (then))))"
              "(module (func i32.const 1 if $l end $l))"))
  (ok (not (same-p "(module (func (block nop)))" "(module (func (block unreachable)))"))))

(deftest module-wrapper-optional
  (ok (same-p "(func) (memory 1)" "(module (func) (memory 1))"))
  (ok (= 2 (length (module-funcs (m "(func) (func)"))))))

(deftest inline-exports
  (ok (same-p "(module (func (export `a`) (export `b`)))"
              "(module (func) (export `a` (func 0)) (export `b` (func 0)))"))
  (ok (same-p "(module (global (export `g`) i32 (i32.const 0)))"
              "(module (global i32 (i32.const 0)) (export `g` (global 0)))"))
  (ok (same-p "(module (memory (export `m`) 1))"
              "(module (memory 1) (export `m` (memory 0)))"))
  (ok (same-p "(module (table (export `t`) 1 funcref))"
              "(module (table 1 funcref) (export `t` (table 0)))")))

(deftest inline-imports
  (ok (same-p "(module (func $f (import `m` `n`) (param i32)))"
              "(module (import `m` `n` (func $f (param i32))))"))
  (ok (same-p "(module (global (import `m` `g`) (mut i32)))"
              "(module (import `m` `g` (global (mut i32))))"))
  (ok (same-p "(module (memory (import `m` `mem`) 1 2))"
              "(module (import `m` `mem` (memory 1 2)))"))
  (ok (same-p "(module (table (import `m` `t`) 1 externref))"
              "(module (import `m` `t` (table 1 externref)))"))
  (ok (same-p "(module (func (export `e`) (import `m` `n`)))"
              "(module (import `m` `n` (func)) (export `e` (func 0)))"))
  (let ((imp (first (module-imports (m "(module (func $f (import `m` `n`) (param i32)))")))))
    (ok (eq :func (import-kind imp)))
    (ok (typep (import-desc imp) 'func))
    (ok (equal "f" (func-name (import-desc imp))))
    (ok (null (func-body (import-desc imp))))))

(deftest type-uses
  (ok (same-p "(module (type $t (func (param i32) (result i32))) (func (type $t) local.get 0))"
              "(module (type $t (func (param i32) (result i32))) (func (type $t) (param i32) (result i32) local.get 0))"))
  (let* ((f (first-func "(module (type $t (func (param i32) (result i32))) (func (type $t) local.get 0))"))
         (use (func-type-use f)))
    (ok (= 0 (idx-value (type-use-index use))))
    (ok (equal "t" (idx-name (type-use-index use))))
    (ok (= 1 (length (type-use-params use))))
    (ok (vt= (cdr (first (type-use-params use))) :i32))
    (ok (vt= (first (type-use-results use)) :i32)))
  (let ((use (func-type-use (first-func "(module (type $t (func (param i32))) (func (type $t) (param $p i32) local.get $p))"))))
    (ok (equal "p" (car (first (type-use-params use)))) "inline param names kept"))
  (ok (same-p "(module (func (param i32 i64)))" "(module (func (param i32) (param i64)))"))
  (ok (same-p "(module (func (result i32 i64) unreachable))" "(module (func (result i32) (result i64) unreachable))"))
  (ok (same-p "(module (func (local i32 i64)))" "(module (func (local i32) (local i64)))"))
  (ok (null (type-use-index (func-type-use (first-func "(module (type (func (param i32))) (func (param i32)))"))))
      "no implicit type index")
  (ok (null (module-types (m "(module (func (param i32)) (func (param f32)))")))
      "no type definitions added"))

(deftest block-types
  (let* ((body (func-body (first-func "(module (type $t (func (param i32) (result i32))) (func (param i32) (result i32) local.get 0 (block (type $t))))")))
         (use (instruction-block-type (second body))))
    (ok (equal "t" (idx-name (type-use-index use))))
    (ok (= 1 (length (type-use-params use)))))
  (let ((use (instruction-block-type (first (func-body (first-func "(module (func (block nop)))"))))))
    (ok (null (type-use-index use)))
    (ok (null (type-use-params use)))
    (ok (null (type-use-results use)))))

(deftest inline-data-and-elem
  (ok (same-p "(module (memory (data `ab` `c`)))"
              "(module (memory 1 1) (data (memory 0) (i32.const 0) `abc`))"))
  (ok (same-p "(module (memory 1) (data (i32.const 0) `abc`))"
              "(module (memory 1) (data (memory 0) (offset (i32.const 0)) `abc`))"))
  (ok (same-p "(module (func $f) (table funcref (elem $f $f)))"
              "(module (func $f) (table 2 2 funcref) (elem (table 0) (i32.const 0) func $f $f))"))
  (ok (same-p "(module (func $f) (table 1 funcref) (elem (i32.const 0) $f))"
              "(module (func $f) (table 1 funcref) (elem (table 0) (offset (i32.const 0)) (ref func) (item ref.func $f)))"))
  (ok (same-p "(module (func $f) (table 1 funcref) (elem (i32.const 0) func $f))"
              "(module (func $f) (table 1 funcref) (elem (i32.const 0) (ref func) (ref.func $f)))"))
  (let ((mod (m "(module (memory (data `ab`)))")))
    (ok (= 2 (length (module-fields mod))))
    (ok (= 1 (limits-min (memory-limits (first (module-memories mod))))))
    (ok (equalp (bytes 97 98) (data-bytes (first (module-datas mod)))))))

(deftest ids-on-every-index-space
  (let ((mod (m "(module
      (type $t (func))
      (global $g (mut i32) (i32.const 0))
      (memory $mem 1)
      (table $tab 1 funcref)
      (func $f (type $t) (local $l i32)
        (global.set $g (local.get $l))
        (drop (table.get $tab (i32.const 0)))
        (call $f)
        (data.drop $d)
        (elem.drop $e))
      (elem $e func $f)
      (data $d `x`))")))
    (let ((body (func-body (first (module-funcs mod)))))
      (ok (equal '("l" "g" "tab" "f" "d" "e")
                 (loop for i in body
                       for a = (first (instruction-args i))
                       when (typep a 'idx) collect (idx-name a)))))
    (ok (equal "e" (elem-name (first (module-elems mod)))))
    (ok (equal "d" (data-name (first (module-datas mod)))))
    (ok (equal "mem" (memory-name (first (module-memories mod)))))
    (ok (equal "tab" (table-name (first (module-tables mod)))))
    (ok (equal "g" (global-name (first (module-globals mod)))))
    (ok (equal "t" (type-def-name (first (module-types mod)))))))

(deftest names-of-locals-and-fields
  (flet ((same-indices-p (a b)
           (equalp (write-wasm (m a) :names nil) (write-wasm (m b)))))
    (ok (same-indices-p
         "(module (type $t (func (param i32 i64))) (func (type $t) (local $x f32) (drop (local.get $x))))"
         "(module (type (func (param i32 i64))) (func (type 0) (local f32) (drop (local.get 2))))")
        "params of a type use without names come before the locals")
    (ok (same-indices-p
         "(module (type $s (struct (field $x i32) (field $y i32))) (type $r (struct (field $y i32)))
            (func (param $p (ref $s)) (param $q (ref $r))
              (drop (struct.get $s $y (local.get $p))) (drop (struct.get $r $y (local.get $q))))
            (func (param $q (ref $s)) (drop (struct.get $s $x (local.get $q)))))"
         "(module (type (struct (field i32) (field i32))) (type (struct (field i32)))
            (func (param (ref 0)) (param (ref 1))
              (drop (struct.get 0 1 (local.get 0))) (drop (struct.get 1 0 (local.get 1))))
            (func (param (ref 0)) (drop (struct.get 0 0 (local.get 0)))))")
        "the same name in two functions and two structs")))

(deftest lisp-reader-never-used
  (ok (syntax-error-of (m "(module (func #.(error `x`)))")))
  (ok (syntax-error-of (m "(module (func (i32.const #x10) drop))")))
  (m "(module (func $zz_never_interned_a (export `ZZ-NEVER-INTERNED-B`) (local $zz_never_interned_c i32)))")
  (ok (null (find-symbol "ZZ_NEVER_INTERNED_A" :keyword)))
  (ok (null (find-symbol "zz_never_interned_a" :keyword)))
  (ok (null (find-symbol "ZZ-NEVER-INTERNED-B" :keyword)))
  (ok (null (find-symbol "ZZ_NEVER_INTERNED_C" :wasm-protocol)))
  (ok (null (find-symbol "zz_never_interned_c" :wasm-protocol))))
