(in-package #:wasm-protocol/tests)

(defparameter *add* "(module (func (result i32) i32.const 1 i32.const 2 i32.add))")

(defun remove-end-label (text)
  "TEXT with \"end $b\" written as \"end\": the printer may repeat the label."
  (let ((at (search "end $b" text)))
    (if at
        (concatenate 'string (subseq text 0 (+ at 3)) (subseq text (+ at 6)))
        text)))

(deftest folded-style
  (let ((text (printed *add* :style :folded)))
    (ok (contains "(i32.add (i32.const 1) (i32.const 2))" text) text))
  (ok (string= (write-wat (m *add*)) (write-wat (m *add*) :style :folded))
      ":folded is the default"))

(deftest flat-style
  (let ((text (printed *add* :style :flat)))
    (ok (contains "i32.const 1 i32.const 2 i32.add" text) text)
    (ok (not (contains "(i32.add" text))))
  (let ((text (printed "(module (func (block $b nop) (loop nop) (if (i32.const 1) (then nop) (else nop))))" :style :flat)))
    (ok (contains "block $b nop end" (remove-end-label text)) text)
    (ok (contains "loop nop end" text))
    (ok (contains "if nop else nop end" text))))

(deftest names-print-back
  (let ((text (printed "(module $m (type $t (func (param i32))) (global $g i32 (i32.const 0)) (func $f (type $t) (param $x i32) (local $y i32) local.get $x local.set $y call $f global.get $g drop))")))
    (ok (contains "(module $m" text) text)
    (ok (contains "(func $f" text))
    (ok (contains "(type $t)" text))
    (ok (contains "(param $x i32)" text))
    (ok (contains "(local $y i32)" text))
    (ok (contains "local.get $x" text))
    (ok (contains "call $f" text))
    (ok (contains "global.get $g" text)))
  (let ((text (printed "(module (func (call 0)) (func (block (br 0))))" :style :flat)))
    (ok (contains "call 0" text) text)
    (ok (contains "br 0" text))))

(deftest numbers-print
  (let ((text (printed "(module (func (drop (i32.const 0xffffffff)) (drop (i64.const 0x10))))" :style :flat)))
    (ok (contains "i32.const -1" text) text)
    (ok (contains "i64.const 16" text))))

(deftest strings-print
  (let ((text (printed "(module (memory 1) (data (i32.const 0) `a\\00\\22\\5c\\ff~`) (func (export `\\u{e9}`)))")))
    (ok (contains "`a\\00\\22\\5c\\ff~`" (substitute #\` #\" text)) text)
    (ok (contains "`\\c3\\a9`" (substitute #\` #\" text)))))

(deftest abbreviations-print-expanded
  (let ((text (printed "(module (func (export `f`)))")))
    (ok (contains "(export `f` (func 0))" (substitute #\` #\" text)) text)))

(deftest write-wat-targets
  (let* ((mod (m *add*))
         (f (first (module-funcs mod)))
         (body (func-body f)))
    (ok (stringp (write-wat mod)))
    (ok (contains "(func" (squash (write-wat f))))
    (ok (equal '(:i32.const :i32.const :i32.add)
               (ops (read-wat-input (write-wat body :style :flat)))))
    (ok (contains "(i32.const 1)" (squash (write-wat (first body)))))
    (ok (contains "(func" (squash (write-wat (list f f)))))
    (let* ((out (make-string-output-stream))
           (result (write-wat mod :stream out)))
      (ok (eq mod result) "returns OBJECT when STREAM is given")
      (ok (contains "i32.add" (get-output-stream-string out))))))

(deftest custom-sections
  (let* ((mod (m "(module (@custom `c` `\\01\\02`) (func) (@custom `d` (after func) `x`))"))
         (cs (module-customs mod)))
    (ok (= 2 (length cs)))
    (ok (equal "c" (custom-name (first cs))))
    (ok (equalp (bytes 1 2) (custom-bytes (first cs))))
    (ok (null (custom-placement (first cs))))
    (ok (equal '(:after :func) (custom-placement (second cs))))
    (ok (round-trip-p mod :folded))
    (ok (round-trip-p mod :flat)))
  (ok (syntax-error-of (m "(module (@name `x`))"))))

(defparameter *kitchen-sink*
  "(module $sink
     (type $sig (func (param i32) (result i32)))
     (import `env` `log` (func $log (param i32)))
     (import `env` `mem` (memory $imem 1))
     (global $counter (mut i32) (i32.const 0))
     (global $ref (mut funcref) (ref.null func))
     (table $tab 2 10 funcref)
     (table $ext 0 externref)
     (func $id (type $sig) (local.get 0))
     (func $main (export `main`) (param $n i32) (result i32) (local $acc i64) (local f32 f64)
       (block $done (result i32)
         (loop $again
           (br_if $done (i32.eqz (local.get $n)) (i32.const 7))
           (local.set $n (i32.sub (local.get $n) (i32.const 1)))
           (global.set $counter (i32.add (global.get $counter) (i32.const 1)))
           (br $again))
         (i32.const 0))
       (drop)
       (if (result i32) (local.get $n)
         (then (call_indirect $tab (type $sig) (i32.const 1) (i32.const 0)))
         (else (select (i32.const 1) (i32.const 2) (local.get $n))))
       (drop)
       (i64.store offset=8 align=4 (i32.const 0) (i64.const -1))
       (f32.store (i32.const 0) (f32.const -nan:0x1234))
       (f64.store (i32.const 0) (f64.const 0x1.5p-3))
       (drop (memory.grow (i32.const 1)))
       (memory.fill (i32.const 0) (i32.const 0) (i32.const 0))
       (memory.init $d (i32.const 0) (i32.const 0) (i32.const 0))
       (data.drop $d)
       (table.init $tab $e (i32.const 0) (i32.const 0) (i32.const 0))
       (table.copy $tab $tab (i32.const 0) (i32.const 0) (i32.const 0))
       (elem.drop $e)
       (drop (table.grow $ext (ref.null extern) (i32.const 1)))
       (drop (ref.is_null (ref.func $id)))
       (br_table 0 0 (i32.const 0))
       (unreachable))
     (start $id2)
     (func $id2)
     (elem $e func $id $main)
     (elem (table $tab) (i32.const 0) funcref (ref.func $id) (ref.null func))
     (elem declare func $id2)
     (data $d `\\00\\01binary`)
     (data (memory $imem) (offset (i32.const 16)) `hi` `\\u{1f600}`)
     (export `tab` (table $tab)))")

(deftest kitchen-sink-round-trip
  (let ((mod (m *kitchen-sink*)))
    (ok (round-trip-p mod :folded))
    (ok (round-trip-p mod :flat))
    (ok (wasm-equal (read-wat (write-wat mod :style :folded))
                    (read-wat (write-wat mod :style :flat))))
    (ok (equal "sink" (module-name (read-wat (write-wat mod :style :flat)))))))
