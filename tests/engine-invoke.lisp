(in-package #:wasm-protocol/engine-tests)

;;; Slice 4: calls, host functions, host errors, traps through an engine.

(defparameter *calls-wat*
  "(module
     (import `h` `log` (func $log (param i32)))
     (func $add (export `add`) (param i32 i32) (result i32)
       (i32.add (local.get 0) (local.get 1)))
     (func (export `pair`) (param i32) (result i32 i32)
       (local.get 0) (i32.sub (i32.const 0) (local.get 0)))
     (func (export `id32`) (param f32) (result f32) (local.get 0))
     (func (export `id64`) (param f64) (result f64) (local.get 0))
     (func (export `idext`) (param externref) (result externref) (local.get 0))
     (func (export `fref`) (result funcref) (ref.func $add))
     (func (export `logged`) (param i32) (call $log (local.get 0)))
     (memory (export `mem`) 1))")

(defun calls-instance (&key (log (lambda (x) (declare (ignore x)) (values))))
  (inst *calls-wat* :imports `(("h" . (("log" . ,(host '(:i32) '() log :name "log")))))))

(deftest invoke-by-name-index-and-extern
  (let ((instance (calls-instance)))
    (ok (equal '(3) (invoke instance "add" '(1 2))) "by export name")
    (ok (equal '(3) (invoke instance 1 '(1 2))) "by function index, imports first")
    (ok (equal '(3) (invoke instance (instance-export instance "add") '(1 2))) "by extern")
    (ok (equal '(3) (call-function (instance-export instance "add") '(1 2))) "call-function directly")
    (ok (equal '(-1) (invoke instance "add" '(#xFFFFFFFF 0))) "unsigned in, signed out")
    (ok (equal '(5 -5) (invoke instance "pair" '(5))) "several results, a list")
    (ok (equal '() (invoke instance "logged" '(1))) "no results")))

(deftest invoke-argument-errors
  (let ((instance (calls-instance)))
    (let ((c (caught (invoke instance "add" '(1)))))
      (ok (typep c 'wasm-value-error))
      (ok (and (typep c 'wasm-value-error)
               (starts-with "arity mismatch" (wasm-value-error-message c)))))
    (ok (typep (caught (invoke instance "add" '(1 2 3))) 'wasm-value-error))
    (let ((c (caught (invoke instance "add" '(1 1.5)))))
      (ok (and (typep c 'wasm-value-error)
               (starts-with "type mismatch" (wasm-value-error-message c))
               (eql 1.5 (wasm-value-error-value c)))))
    (ok (typep (caught (invoke instance "add" (list 1 (expt 2 32)))) 'wasm-value-error))))

(deftest invoke-access-errors
  (let ((instance (calls-instance)))
    (let ((c (caught (invoke instance "nope" '()))))
      (ok (typep c 'wasm-access-error))
      (ok (and (typep c 'wasm-access-error)
               (starts-with "unknown export" (wasm-access-error-message c)))))
    (let ((c (caught (invoke instance "mem" '()))))
      (ok (and (typep c 'wasm-access-error)
               (starts-with "not a function" (wasm-access-error-message c)))))
    (let ((c (caught (invoke instance 99 '()))))
      (ok (and (typep c 'wasm-access-error)
               (starts-with "unknown function 99" (wasm-access-error-message c)))))))

(deftest float-bits-pass-through
  (let ((instance (calls-instance)))
    (dolist (bits '(#x7FA00001 #xFFC00000 #x80000000 #x7F800000 #x00000001))
      (let ((result (first (invoke instance "id32" (list (f32 bits))))))
        (ok (and (wasm-float-p result) (eql bits (wasm-float-bits result)))
            (format nil "f32 #x~8,'0X" bits))))
    (let ((result (first (invoke instance "id64" (list (f64 #x7FF4000000000001))))))
      (ok (and (wasm-float-p result) (eq :f64 (wasm-float-kind result))
               (eql #x7FF4000000000001 (wasm-float-bits result)))))
    (ok (equalp (list (f32 #x3FC00000)) (invoke instance "id32" '(1.5))) "a Lisp real in, a wasm-float out")))

(deftest references-pass-through
  (let* ((instance (calls-instance))
         (object (list :host)))
    (ok (eq object (first (invoke instance "idext" (list object)))) "externref kept EQ")
    (ok (eq :null (first (invoke instance "idext" '(:null)))))
    (let ((f (first (invoke instance "fref" '()))))
      (ok (typep f 'function-extern) "a funcref result is a function extern")
      (ok (eq (instance-export instance "add") f))
      (ok (and (typep f 'function-extern) (equal '(7) (invoke instance f '(3 4))))))))

;;; WebAssembly 3.0 slice 5 (wasm-protocol#34): v128 through invoke and host functions.

(defparameter *v128-wat*
  "(module (import `h` `swap` (func $s (param v128) (result v128)))
     (func (export `call`) (param v128) (result v128) (call $s (local.get 0)))
     (func (export `id`) (param v128) (result v128) (local.get 0)))")

(deftest v128-pass-through
  (let* ((seen '())
         (result -1)
         (instance (inst *v128-wat*
                         :imports `(("h" . (("swap" . ,(host '(:v128) '(:v128)
                                                             (lambda (x) (push x seen) result)
                                                             :name "swap"))))))))
    (ok (equal (list #x0F0E0D0C0B0A09080706050403020100)
               (invoke instance "id" (list #x0F0E0D0C0B0A09080706050403020100)))
        "a v128 in and out")
    (ok (equal (list (1- (expt 2 128))) (invoke instance "id" '(-1))) "negative in, unsigned out")
    (ok (typep (caught (invoke instance "id" (list (expt 2 128)))) 'wasm-value-error) "out of range")
    (ok (typep (caught (invoke instance "id" (list (f32 0)))) 'wasm-value-error))
    (ok (equal (list (1- (expt 2 128))) (invoke instance "call" '(-2)))
        "a host result taken modulo 2^128")
    (ok (equal (list (- (expt 2 128) 2)) seen) "host arguments are unsigned")
    (setf result (expt 2 128))
    (ok (typep (caught (invoke instance "call" '(0))) 'wasm-value-error) "a host result out of range"))
  (let ((h (host '(:v128 :i32) '(:v128) (lambda (v i) (declare (ignore i)) v))))
    (ok (equal '((:v128 :i32) (:v128)) (type-signature (host-function-type h))))
    (ok (equal (list (1- (expt 2 128))) (call-function h '(-1 0))) "call-function converts too")))

(deftest host-functions
  (let* ((seen '())
         (instance (calls-instance :log (lambda (x) (push x seen) (values)))))
    (invoke instance "logged" '(#xFFFFFFFF))
    (ok (equal '(-1) seen) "host arguments are wasm values"))
  (let ((h (make-host-function '((:i32 :i64) (:f32)) (lambda (a b) (declare (ignore a b)) 1)
                               :name "h")))
    (ok (typep h 'host-function))
    (ok (typep h 'function-extern))
    (ok (eq :func (extern-kind h)))
    (ok (equal "h" (host-function-name h)))
    (ok (functionp (host-function-function h)))
    (ok (equal '((:i32 :i64) (:f32)) (type-signature (host-function-type h))))
    (ok (equal '((:i32 :i64) (:f32)) (type-signature (extern-type h))))
    (ok (equalp (list (f32 #x3F800000)) (call-function h '(1 2))) "results converted to the result types"))
  (let ((h (make-host-function (extern-type (instance-export (calls-instance) "add"))
                               (lambda (a b) (values (- a b))))))
    (ok (equal '(1) (call-function h '(3 2))) "a func-type works as the type"))
  (let ((two (host '() '(:i32 :i32) (lambda () (values 1 2)))))
    (ok (equal '(1 2) (call-function two '())) "multiple values are the results")))

(deftest host-results-checked
  (let ((wrong-type (host '() '(:i32) (lambda () "no")))
        (wrong-count (host '() '(:i32) (lambda () (values 1 2)))))
    (ok (typep (caught (call-function wrong-type '())) 'wasm-value-error))
    (let ((c (caught (call-function wrong-count '()))))
      (ok (and (typep c 'wasm-value-error)
               (starts-with "arity mismatch" (wasm-value-error-message c)))))))

(defparameter *host-error-wat*
  "(module (import `h` `f` (func $f (result i32)))
           (func (export `g`) (result i32) (i32.add (call $f) (i32.const 1))))")

(defun host-error-instance (function)
  (inst *host-error-wat* :imports `(("h" . (("f" . ,(host '() '(:i32) function :name "f")))))))

(deftest host-error-wraps-the-cause
  (let* ((instance (host-error-instance (lambda () (error "boom ~D" 1))))
         (c (caught (invoke instance "g" '()))))
    (ok (typep c 'wasm-host-error))
    (ok (and (typep c 'wasm-host-error)
             (typep (wasm-host-error-cause c) 'simple-error)
             (search "boom 1" (princ-to-string (wasm-host-error-cause c)))))
    (ok (and (typep c 'wasm-host-error)
             (typep (wasm-host-error-function c) 'host-function)
             (equal "f" (host-function-name (wasm-host-error-function c)))))
    (ok (and (typep c 'wasm-host-error) (null (wasm-host-error-arguments c))))))

(deftest host-error-use-value
  ;; VALUE-OR-CONDITION is outside the HANDLER-BIND, so the handler runs first.
  (let ((instance (host-error-instance (lambda () (error "boom")))))
    (ok (equal '(42)
               (value-or-condition
                (handler-bind ((wasm-host-error
                                 (lambda (c)
                                   (let ((restart (find-restart 'use-value c)))
                                     (when restart (invoke-restart restart '(41)))))))
                  (invoke instance "g" '()))))
        "use-value returns the host results; the wasm caller goes on")))

(deftest host-error-keeps-host-restarts
  (let ((instance (host-error-instance
                   (lambda () (restart-case (error "boom") (host-fallback () 7))))))
    (ok (equal '(8)
               (value-or-condition
                (handler-bind ((wasm-host-error
                                 (lambda (c)
                                   (declare (ignore c))
                                   ;; No condition argument: HOST-FALLBACK belongs to the
                                   ;; original error, not to the wasm-host-error.
                                   (let ((restart (find-restart 'host-fallback)))
                                     (when restart (invoke-restart restart))))))
                  (invoke instance "g" '()))))
        "signalled from a handler of the original: the host's own restarts are live")))

(deftest nested-traps-pass-through-host-functions
  (let* ((callee (inst "(module (func (export `boom`) (result i32) unreachable))"))
         (instance (host-error-instance (lambda () (first (invoke callee "boom" '())))))
         (c (caught (invoke instance "g" '()))))
    (ok (typep c 'wasm-unreachable) "a trap of a nested call is not wrapped")
    (ng (typep c 'wasm-host-error))))

(deftest exceptions-pass-through-host-functions
  (let* ((tag (make-host-tag (list (make-val-type :i32))))
         (instance (calls-instance :log (lambda (x) (throw-exception tag x))))
         (c (caught (invoke instance "logged" '(5)))))
    (ok (typep c 'wasm-exception) "a host function's wasm-exception reaches the caller as it is")
    (ng (typep c 'wasm-host-error))
    (when (typep c 'wasm-exception)
      (ok (eq tag (wasm-exception-tag c)))
      (ok (equal '(5) (wasm-exception-values c))))))

(deftest traps-through-an-engine
  (let* ((module (module-of "(module
                     (func $f (export `f`) (param i32) (result i32)
                       (if (result i32) (local.get 0)
                         (then (i32.const 1))
                         (else unreachable))))"))
         (instance (instantiate (engine) module))
         (func (first (module-funcs module)))
         (c (caught (invoke instance "f" '(0)))))
    (ok (equal '(1) (invoke instance "f" '(1))))
    (ok (typep c 'wasm-unreachable))
    (when (typep c 'wasm-trap)
      (ok (eq instance (wasm-trap-instance c)))
      (ok (eq func (wasm-trap-field c)))
      (ok (eql 0 (idx-value (wasm-trap-index c))))
      (ok (equal "f" (idx-name (wasm-trap-index c))))
      (ok (eq (first (instruction-else (second (func-body func)))) (wasm-trap-instruction c)))
      (ok (equal '(:body 1 :else 0) (wasm-trap-path c)))
      (ok (starts-with "unreachable" (wasm-trap-message c)))))
  (let ((instance (inst "(module (func (export `div`) (param i32 i32) (result i32)
                                   (i32.div_s (local.get 0) (local.get 1))))")))
    (ok (equal '(-3) (invoke instance "div" '(-7 2))))
    (ok (typep (caught (invoke instance "div" '(1 0))) 'wasm-integer-divide-by-zero))
    (ok (typep (caught (invoke instance "div" (list (expt 2 31) -1))) 'wasm-integer-overflow))))

(deftest traps-are-signalled-before-unwinding
  (let* ((instance (inst "(module (func (export `u`) unreachable))"))
         (seen nil))
    (caught (handler-bind ((wasm-trap (lambda (c) (setf seen (wasm-trap-instruction c)))))
              (invoke instance "u" '())))
    (ok (typep seen 'instruction) "a handler-bind handler sees the trap")))
