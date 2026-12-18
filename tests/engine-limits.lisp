(in-package #:wasm-protocol/engine-tests)

;;; Slice 4: bounded depth and fuel, per engine and per call.

(defparameter *limits-wat*
  "(module
     (func $down (export `down`) (param i32) (result i32)
       (if (result i32) (i32.eqz (local.get 0))
         (then (i32.const 0))
         (else (call $down (i32.sub (local.get 0) (i32.const 1))))))
     (func $runaway (export `runaway`) (call $runaway)))")

(deftest engine-limit-defaults
  (let ((engine (make-instance 'bare-engine)))
    (ok (eql 10000 (engine-max-depth engine)) "default depth")
    (ok (null (engine-fuel engine)) "no fuel bound by default"))
  (let ((engine (make-instance 'bare-engine :max-depth 50 :fuel 1000)))
    (ok (eql 50 (engine-max-depth engine)))
    (ok (eql 1000 (engine-fuel engine)))
    (setf (engine-max-depth engine) 60
          (engine-fuel engine) nil)
    (ok (eql 60 (engine-max-depth engine)))
    (ok (null (engine-fuel engine)))))

(deftest call-depth-bounded
  (let ((instance (inst *limits-wat* :engine (engine :max-depth 10))))
    (ok (equal '(0) (invoke instance "down" '(5))) "6 frames fit")
    (let ((c (caught (invoke instance "down" '(20)))))
      (ok (typep c 'wasm-call-stack-exhausted))
      (ok (and (typep c 'wasm-trap) (starts-with "call stack exhausted" (wasm-trap-message c)))))
    (ok (equal '(0) (invoke instance "down" '(20) :max-depth 30)) "per call wins")
    (ok (typep (caught (invoke instance "down" '(5) :max-depth 3)) 'wasm-call-stack-exhausted))
    (ok (typep (caught (invoke instance "runaway" '())) 'wasm-call-stack-exhausted)
        "runaway recursion stops")))

(deftest fuel-bounded
  (let ((instance (inst *limits-wat* :engine (engine :max-depth 1000000))))
    (let ((c (caught (invoke instance "runaway" '() :fuel 100))))
      (ok (typep c 'wasm-fuel-exhausted))
      (ok (and (typep c 'wasm-exhaustion) (starts-with "fuel exhausted" (wasm-trap-message c)))))
    (ok (equal '(0) (invoke instance "down" '(3) :fuel 10000)) "enough fuel")
    (ok (typep (caught (invoke instance "down" '(3) :fuel 1)) 'wasm-fuel-exhausted))
    (ok (typep (caught (invoke instance "down" '(3) :fuel 0)) 'wasm-fuel-exhausted)))
  (let ((instance (inst *limits-wat* :engine (engine :fuel 5))))
    (ok (typep (caught (invoke instance "down" '(3))) 'wasm-fuel-exhausted) "the engine's fuel")
    (ok (equal '(0) (invoke instance "down" '(3) :fuel 10000)) "per call wins")))
