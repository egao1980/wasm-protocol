(in-package #:wasm-protocol/engine-tests)

;;; Slice 4: the conformance runner over hand-written scripts
;;; (tests/fixtures/engine/). Failing commands carry ";; expect-fail" on their
;;; first line.

(defun expected-failure-lines (path)
  (with-open-file (in path :external-format :utf-8)
    (loop for line = (read-line in nil)
          for n from 1
          while line
          when (search ";; expect-fail" line)
            collect n)))

(defun runner-engine ()
  (engine :max-depth 50 :fuel 100000))

(defparameter *all-kinds-counts*
  '((:module 3 4) (:assert-return 15 21) (:invoke 1 2) (:assert-trap 5 8)
    (:assert-exhaustion 1 2) (:assert-malformed 2 3) (:assert-invalid 1 3)
    (:register 1 1) (:assert-unlinkable 2 3) (:assert-uninstantiable 1 2))
  "(kind passed total) of all-kinds.wast, kinds in order of first appearance.")

(deftest runner-counts-per-kind
  (let ((report (run-wast (engine-fixture "all-kinds.wast") (runner-engine))))
    (ok (typep report 'wast-report))
    (ok (equal "all-kinds.wast" (wast-report-name report)) "named after the file")
    (ok (equal (mapcar #'first *all-kinds-counts*) (wast-report-kinds report))
        "kinds in order of first appearance")
    (dolist (row *all-kinds-counts*)
      (ok (eql (second row) (wast-report-passed report (first row)))
          (format nil "~(~A~) passed ~D" (first row) (second row)))
      (ok (eql (third row) (wast-report-total report (first row)))
          (format nil "~(~A~) total ~D" (first row) (third row))))
    (ok (eql 0 (wast-report-total report :get)) "a kind that does not occur counts 0")
    (ok (eql 0 (wast-report-passed report :get)))))

(deftest runner-failures
  (let* ((path (engine-fixture "all-kinds.wast"))
         (report (run-wast path (runner-engine)))
         (failures (wast-report-failures report)))
    (ok (equal (expected-failure-lines path) (mapcar #'wast-failure-line failures))
        "exactly the marked commands fail, in script order")
    (ok (every (lambda (f) (typep f 'wast-failure)) failures))
    (ok (every (lambda (f) (and (stringp (wast-failure-reason f))
                                (plusp (length (wast-failure-reason f)))))
               failures)
        "every failure has a reason")
    (ok (equal '(:assert-return :assert-return :assert-return :assert-return :assert-return
                 :assert-return :assert-trap :assert-trap :assert-exhaustion :assert-malformed
                 :assert-invalid :assert-invalid :assert-unlinkable :assert-trap
                 :assert-uninstantiable :module :invoke)
               (mapcar #'wast-failure-kind failures)))
    (let ((mul (find-if (lambda (f) (search "mul" (or (wast-failure-reason f) ""))) failures)))
      (ok mul "the engine's Lisp error is the reason of its command"))))

(deftest runner-summary
  (let ((report (run-wast (engine-fixture "all-kinds.wast") (runner-engine))))
    (ok (equal (concatenate 'string
                            "all-kinds.wast: module 3/4, assert_return 15/21, invoke 1/2, "
                            "assert_trap 5/8, assert_exhaustion 1/2, assert_malformed 2/3, "
                            "assert_invalid 1/3, register 1/1, assert_unlinkable 2/3, "
                            "assert_uninstantiable 1/2")
               (wast-report-summary report)))))

(deftest runner-sources
  (let ((text "(module (func (export `one`) (result i32) (i32.const 1)))
               (assert_return (invoke `one`) (i32.const 1))"))
    (let ((report (run-wast (w text) (runner-engine))))
      (ok (equal "wast" (wast-report-name report)) "a string source: the default name")
      (ok (eql 1 (wast-report-passed report :assert-return))))
    (let ((report (run-wast (read-wast (w text)) (runner-engine) :name "listed")))
      (ok (equal "listed" (wast-report-name report)) "a list of commands, NAME given")
      (ok (eql 1 (wast-report-total report :module)))
      (ok (null (wast-report-failures report))))))

(deftest runner-unreadable-script
  (let ((report (value-or-condition
                  (run-wast "(module) (assert_return (invoke \"x\")" (runner-engine)))))
    (ok (typep report 'wast-report) "no condition escapes")
    (when (typep report 'wast-report)
      (ok (equal '(:script) (mapcar #'wast-failure-kind (wast-report-failures report))))
      (ok (eql 1 (wast-report-total report :script)))
      (ok (eql 0 (wast-report-passed report :script))))))

(deftest runner-registry-and-output
  (let* ((provider (inst "(module (func (export `nine`) (result i32) (i32.const 9)))"))
         (output (make-string-output-stream))
         (report (run-wast (w "(module (import `extra` `nine` (func $n (result i32)))
                                       (import `spectest` `print_i32` (func $p (param i32)))
                                       (func (export `run`) (result i32) (call $p (i32.const 5)) (call $n)))
                               (assert_return (invoke `run`) (i32.const 9))")
                           (runner-engine)
                           :registry `(("extra" . ,provider))
                           :output output)))
    (ok (eql 1 (wast-report-passed report :assert-return)) "REGISTRY modules are importable")
    (ok (starts-with "print_i32" (get-output-stream-string output)) "spectest prints to OUTPUT")))

(deftest runner-assert-exception
  (let* ((tag (make-host-tag '()))
         (provider (inst "(module (import `h` `boom` (func $b)) (import `h` `fine` (func $f))
                                  (export `boom` (func $b)) (export `fine` (func $f)))"
                         :imports `(("h" . (("boom" . ,(host '() '() (lambda () (throw-exception tag))))
                                            ("fine" . ,(host '() '() (lambda () (values)))))))))
         (report (run-wast (w "(module (import `extra` `boom` (func $b)) (import `extra` `fine` (func $f))
  (func (export `throws`) (call $b))
  (func (export `returns`) (call $f))
  (func (export `traps`) unreachable))
(assert_exception (invoke `throws`))
(assert_exception (invoke `returns`))
(assert_exception (invoke `traps`))
(assert_trap (invoke `throws`) `unreachable`)")
                           (runner-engine)
                           :registry `(("extra" . ,provider)))))
    (ok (equal '(:module :assert-exception :assert-trap) (wast-report-kinds report)))
    (ok (eql 1 (wast-report-passed report :assert-exception)) "passes when the action signals wasm-exception")
    (ok (eql 3 (wast-report-total report :assert-exception)))
    (ok (eql 0 (wast-report-passed report :assert-trap)) "assert_trap does not accept an exception")
    (ok (equal '(6 7 8) (mapcar #'wast-failure-line (wast-report-failures report)))
        "no exception, a trap, and an exception for assert_trap fail")
    (ok (search "assert_exception 1/3" (wast-report-summary report)))))

;;; WebAssembly 3.0 slice 5 (wasm-protocol#34): v128 results lane by lane, `either`.

(defparameter *v128-script*
  "(module (func (export `id`) (param v128) (result v128) (local.get 0))
        (func (export `id32`) (param i32) (result i32) (local.get 0)))
(assert_return (invoke `id` (v128.const i8x16 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15)) (v128.const i32x4 0x03020100 0x07060504 0x0b0a0908 0x0f0e0d0c))
(assert_return (invoke `id` (v128.const i32x4 -1 0 0 0)) (v128.const i64x2 0xffffffff 0))
(assert_return (invoke `id` (v128.const f32x4 nan 1 nan:0x600000 -nan)) (v128.const f32x4 nan:canonical 1 nan:arithmetic nan:canonical))
(assert_return (invoke `id` (v128.const f32x4 nan:0x600000 0 0 0)) (v128.const f32x4 nan:canonical 0 0 0))
(assert_return (invoke `id` (v128.const f32x4 nan:0x200000 0 0 0)) (v128.const f32x4 nan:arithmetic 0 0 0))
(assert_return (invoke `id` (v128.const f64x2 -nan 0x1p-1074)) (v128.const f64x2 nan:canonical 0x1p-1074))
(assert_return (invoke `id` (v128.const f32x4 1 2 3 4)) (v128.const f32x4 1 2 3 5))
(assert_return (invoke `id` (v128.const i16x8 1 2 3 4 5 6 7 8)) (either (v128.const i16x8 0 0 0 0 0 0 0 0) (v128.const i16x8 1 2 3 4 5 6 7 8)))
(assert_return (invoke `id` (v128.const i16x8 1 2 3 4 5 6 7 8)) (either (v128.const i16x8 0 0 0 0 0 0 0 0) (v128.const i16x8 8 7 6 5 4 3 2 1)))
(assert_return (invoke `id32` (i32.const 2)) (either (i32.const 1) (i32.const 2)))
(assert_return (invoke `id32` (i32.const 3)) (either (i32.const 1) (i32.const 2)))
(assert_return (invoke `id` (v128.const f32x4 nan 0 0 0)) (either (v128.const i32x4 0 0 0 0) (v128.const f32x4 nan:canonical 0 0 0)))"
  "Lines 3-14, one command each; 6, 7, 9, 11 and 13 fail.")

(deftest runner-v128-lane-patterns-and-either
  (let ((report (run-wast (w *v128-script*) (runner-engine))))
    (ok (eql 1 (wast-report-passed report :module)))
    (ok (eql 12 (wast-report-total report :assert-return)))
    (ok (eql 7 (wast-report-passed report :assert-return))
        "lane patterns checked lane by lane; either passes on any alternative")
    (ok (equal '(6 7 9 11 13) (mapcar #'wast-failure-line (wast-report-failures report)))
        "an arithmetic NaN is not canonical, a signalling NaN not arithmetic, a wrong lane, no alternative")))

;;; WebAssembly 3.0 slice 6 (wasm-protocol#35): GC result patterns and host
;;; references. (ref.host N) is the host object N as an anyref (any.convert_extern
;;; of (ref.extern N): the same Lisp object N); (ref.i31) / (ref.struct) /
;;; (ref.array) / (ref.eq) match any non-null reference of that kind;
;;; (ref.extern) with no number any non-null externref.

(defparameter *gc-script*
  "(module (import `extra` `i31` (func $i (result i31ref)))
        (import `extra` `obj` (func $o (result externref)))
  (func (export `id`) (param anyref) (result anyref) (local.get 0))
  (func (export `i31`) (result i31ref) (call $i))
  (func (export `ext`) (result externref) (call $o))
  (func (export `null`) (result externref) (ref.null extern)))
(assert_return (invoke `id` (ref.host 1)) (ref.host 1))
(assert_return (invoke `id` (ref.host 1)) (ref.host 2))
(assert_return (invoke `id` (ref.null any)) (ref.null))
(assert_return (invoke `id` (ref.null any)) (ref.null any))
(assert_return (invoke `i31`) (ref.i31))
(assert_return (invoke `i31`) (ref.eq))
(assert_return (invoke `i31`) (ref.struct))
(assert_return (invoke `i31`) (ref.array))
(assert_return (invoke `ext`) (ref.extern))
(assert_return (invoke `null`) (ref.extern))
(assert_return (invoke `id` (ref.host 1)) (ref.i31))
(assert_return (invoke `i31`) (ref.null))"
  "Lines 7-18, one command each; 8, 13, 14, 16, 17 and 18 fail.")

(deftest runner-gc-patterns-and-host-references
  (let* ((i31 (gc-ref-type :i31))
         (provider (inst "(module (import `h` `i31` (func $i (result i31ref)))
                                  (import `h` `obj` (func $o (result externref)))
                                  (export `i31` (func $i)) (export `obj` (func $o)))"
                         :imports `(("h" . (("i31" . ,(host '() (list i31) (lambda () (make-i31 3))))
                                            ("obj" . ,(host '() '(:externref) (lambda () (list :thing)))))))))
         (report (run-wast (w *gc-script*) (runner-engine) :registry `(("extra" . ,provider)))))
    (ok (eql 1 (wast-report-passed report :module)))
    (ok (eql 12 (wast-report-total report :assert-return)))
    (ok (eql 6 (wast-report-passed report :assert-return)))
    (ok (equal '(8 13 14 16 17 18) (mapcar #'wast-failure-line (wast-report-failures report)))
        "another host object, an i31 is no struct or array, null is no (ref.extern), a host object no i31, an i31 not null")))

(deftest runner-files
  (let ((reports (run-wast-files (list (engine-fixture "all-kinds.wast")
                                       (engine-fixture "second.wast"))
                                 (runner-engine))))
    (ok (= 2 (length reports)))
    (ok (equal '("all-kinds.wast" "second.wast") (mapcar #'wast-report-name reports)))
    (let ((second (second reports)))
      (ok (eql 1 (wast-report-passed second :assert-return)))
      (ok (eql 2 (wast-report-total second :assert-return)))
      (ok (equal (expected-failure-lines (engine-fixture "second.wast"))
                 (mapcar #'wast-failure-line (wast-report-failures second)))))))
