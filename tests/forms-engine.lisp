(in-package #:wasm-protocol/engine-tests)

;;; Slice 9 (wasm-protocol#56): instantiate takes a module, WAT text or forms.

(deftest forms-instantiate
  (let ((instance (instantiate (engine)
                               '((module
                                  (func (export "add") (param i32 i32) (result i32)
                                    (i32.add (local.get 0) (local.get 1))))))))
    (ok (typep instance 'wasm-instance))
    (ok (equal '(3) (invoke instance "add" '(1 2))) "forms"))
  (let ((instance (instantiate (engine) '((func (export "k") (result i32) (i32.const 7))))))
    (ok (equal '(7) (invoke instance "k" '())) "bare fields are a module"))
  (let ((instance (instantiate (engine) (w "(module (func (export `k`) (result i32) (i32.const 8)))"))))
    (ok (equal '(8) (invoke instance "k" '())) "WAT text")))
