(in-package #:wasm-protocol/tests)

;;; WebAssembly 3.0 slice 2 (wasm-protocol#31): return_call, return_call_indirect.

(defparameter *tail-wat*
  "(module (type $t (func (param i32) (result i32)))
  (table 1 funcref)
  (func $f (type $t) (local.get 0))
  (func (param i32) (result i32) (return_call $f (local.get 0)))
  (func (param i32) (result i32) (return_call_indirect (type $t) (local.get 0) (i32.const 0))))")

(deftest tail-call-binary
  (let ((octets (write-wasm (m *tail-wat*) :names nil :comments nil)))
    (ok (contains-octets (bytes #x20 0 #x12 0 #x0B) octets) "return_call 0x12 funcidx")
    (ok (contains-octets (bytes #x41 0 #x13 0 0 #x0B) octets) "return_call_indirect 0x13 typeidx tableidx")
    (ok (let ((module (m *tail-wat*)))
          (wasm-equal (read-wasm (write-wasm module)) (module-binary-form module))))))

(deftest tail-call-text-round-trip
  (let ((module (m *tail-wat*)))
    (ok (wasm-equal (read-wat (write-wat module)) module))
    (ok (find-op :return_call (func-body (second (module-funcs module)))))
    (ok (find-op :return_call_indirect (func-body (third (module-funcs module)))))))

(deftest tail-call-validation
  (ok (null (validation-message (m *tail-wat*))))
  (ok (equal "type mismatch"
             (validation-message (m "(module (func $f (result i64) (i64.const 0))
  (func (result i32) (return_call $f)))")))
      "the callee's results must match the caller's")
  (ok (null (validation-message (m "(module (func $f (result i32) (i32.const 0))
  (func (result i32) (return_call $f) (i64.const 0) (drop)))")))
      "code after a tail call is unreachable")
  (ok (equal "type mismatch"
             (validation-message (m "(module (table 1 funcref) (func (result i32)
  (return_call_indirect (result i64) (i32.const 0))))")))))
