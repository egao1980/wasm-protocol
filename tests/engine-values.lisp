(in-package #:wasm-protocol/engine-tests)

;;; Slice 4: values between Lisp and wasm.

(deftest integers-in-either-range-out-signed
  (ok (eql -1 (to-wasm-value #xFFFFFFFF :i32)))
  (ok (eql -1 (to-wasm-value -1 :i32)))
  (ok (eql 7 (to-wasm-value 7 :i32)))
  (ok (eql (- (expt 2 31)) (to-wasm-value (expt 2 31) :i32)))
  (ok (eql (1- (expt 2 31)) (to-wasm-value (1- (expt 2 31)) :i32)))
  (ok (eql -1 (to-wasm-value (1- (expt 2 64)) :i64)))
  (ok (eql (- (expt 2 63)) (to-wasm-value (- (expt 2 63)) :i64)))
  (ok (eql 5 (to-wasm-value 5 (make-val-type :i64))) "a val-type works as the type"))

(deftest integers-out-of-range-or-not-integers
  (dolist (case (list (list (expt 2 32) :i32)
                      (list (1- (- (expt 2 31))) :i32)
                      (list (expt 2 64) :i64)
                      (list 1.0 :i32)
                      (list 1/2 :i64)
                      (list (f32 0) :i32)
                      (list :null :i32)))
    (let ((c (caught (to-wasm-value (first case) (second case)))))
      (ok (typep c 'wasm-value-error) (format nil "~S as ~S" (first case) (second case)))
      (ok (and (typep c 'wasm-value-error)
               (starts-with "type mismatch" (wasm-value-error-message c))
               (eql (first case) (wasm-value-error-value c))))))
  (let ((c (caught (to-wasm-value (expt 2 32) :i32))))
    (ok (and (typep c 'wasm-value-error)
             (eq :i32 (val-type-key (wasm-value-error-type c))))
        "the type slot is a val-type")))

(deftest signed-and-unsigned-helpers
  (ok (eql #xFFFFFFFF (wasm-unsigned -1 32)))
  (ok (eql -1 (wasm-signed #xFFFFFFFF 32)))
  (ok (eql (1- (expt 2 64)) (wasm-unsigned -1 64)))
  (ok (eql (- (expt 2 63)) (wasm-signed (expt 2 63) 64)))
  (ok (eql 5 (wasm-signed 5 32)))
  (ok (eql 5 (wasm-unsigned 5 64))))

(deftest wasm-float-structure
  (let ((x (make-wasm-float :f32 #x7FA00001)))
    (ok (wasm-float-p x))
    (ok (typep x 'wasm-float))
    (ok (eq :f32 (wasm-float-kind x)))
    (ok (eql #x7FA00001 (wasm-float-bits x)))
    (ok (equalp x (make-wasm-float :f32 #x7FA00001)) "equal kind and bits are EQUALP")
    (ng (equalp x (make-wasm-float :f64 #x7FA00001)))
    (ng (equalp x (make-wasm-float :f32 #x7FA00002)))
    (ng (wasm-float-p 1.0))))

(deftest wasm-float-from-lisp-numbers
  (ok (eql #x3FC00000 (wasm-float-bits (wasm-float :f32 3/2))))
  (ok (eql #x3FC00000 (wasm-float-bits (wasm-float :f32 1.5d0))))
  (ok (eql #x3FD5555555555555 (wasm-float-bits (wasm-float :f64 1/3))) "nearest-even from the exact rational")
  (ok (eql #x3DCCCCCD (wasm-float-bits (wasm-float :f32 1/10))))
  (ok (eql #x3FB999999999999A (wasm-float-bits (wasm-float :f64 0.1d0))))
  (ok (eql #x4426A666 (wasm-float-bits (wasm-float :f32 6666/10))))
  (ok (eql 0 (wasm-float-bits (wasm-float :f32 0))))
  (ok (eql #x80000000 (wasm-float-bits (wasm-float :f32 -0.0))) "negative zero kept")
  (ok (eql #x8000000000000000 (wasm-float-bits (wasm-float :f64 -0.0d0))))
  (ok (eql #x7F800000 (wasm-float-bits (wasm-float :f32 :infinity))))
  (ok (eql #xFF800000 (wasm-float-bits (wasm-float :f32 :-infinity))))
  (ok (eql #x7FF0000000000000 (wasm-float-bits (wasm-float :f64 :infinity))))
  (ok (eql #x7FC00000 (wasm-float-bits (wasm-float :f32 :nan))) ":nan is the canonical NaN")
  (ok (eql #x7FF8000000000000 (wasm-float-bits (wasm-float :f64 :nan))))
  (ok (eql #x7F800000 (wasm-float-bits (wasm-float :f32 (expt 10 300)))) "overflow rounds to infinity")
  (ok (eql #xFF800000 (wasm-float-bits (wasm-float :f32 (- (expt 10 300))))))
  (ok (eql 1 (wasm-float-bits (wasm-float :f64 (expt 2 -1074)))) "smallest subnormal")
  (ok (eq :f64 (wasm-float-kind (wasm-float :f64 1)))))

(deftest wasm-float-to-lisp-numbers
  (ok (eql 1.5f0 (wasm-float-number (f32 #x3FC00000))))
  (ok (eql 0.1d0 (wasm-float-number (f64 #x3FB999999999999A))))
  (ok (eql -0.0f0 (wasm-float-number (f32 #x80000000))))
  (ok (eql -0.0d0 (wasm-float-number (f64 #x8000000000000000))))
  (ok (typep (wasm-float-number (f32 #x3FC00000)) 'single-float))
  (ok (typep (wasm-float-number (f64 #x3FC00000)) 'double-float))
  (ok (eq :infinity (wasm-float-number (f32 #x7F800000))))
  (ok (eq :-infinity (wasm-float-number (f64 #xFFF0000000000000))))
  (ok (eq :nan (wasm-float-number (f32 #x7FA00001))))
  (ok (eq :nan (wasm-float-number (f64 #xFFF8000000000000))))
  (ok (= (expt 2 -149) (rational (wasm-float-number (f32 1)))) "subnormal exact"))

(deftest nan-predicates
  (ok (wasm-float-nan-p (f32 #x7FC00000)))
  (ok (wasm-float-nan-p (f32 #x7F800001)))
  (ng (wasm-float-nan-p (f32 #x7F800000)) "infinity is not a NaN")
  (ng (wasm-float-nan-p (f64 #x3FF0000000000000)))
  (ok (wasm-float-canonical-nan-p (f32 #x7FC00000)))
  (ok (wasm-float-canonical-nan-p (f32 #xFFC00000)) "sign ignored")
  (ng (wasm-float-canonical-nan-p (f32 #x7FC00001)))
  (ok (wasm-float-canonical-nan-p (f64 #x7FF8000000000000)))
  (ok (wasm-float-canonical-nan-p (f64 #xFFF8000000000000)))
  (ng (wasm-float-canonical-nan-p (f64 #x7FF8000000000001)))
  (ok (wasm-float-arithmetic-nan-p (f32 #x7FC00000)))
  (ok (wasm-float-arithmetic-nan-p (f32 #x7FC00001)))
  (ok (wasm-float-arithmetic-nan-p (f32 #xFFE00000)))
  (ng (wasm-float-arithmetic-nan-p (f32 #x7FA00000)) "quiet bit clear")
  (ok (wasm-float-arithmetic-nan-p (f64 #x7FF8000000000001)))
  (ng (wasm-float-arithmetic-nan-p (f64 #x7FF4000000000000)))
  (ng (wasm-float-arithmetic-nan-p (f64 #x7FF0000000000000))))

(deftest float-values-convert
  (let ((nan (f32 #x7FA00001)))
    (ok (eq nan (to-wasm-value nan :f32)) "a wasm-float of the kind is kept as it is"))
  (ok (equalp (f32 #x3FC00000) (to-wasm-value 1.5 :f32)))
  (ok (equalp (f32 #x3FC00000) (to-wasm-value 3/2 :f32)))
  (ok (equalp (f64 #x3FF8000000000000) (to-wasm-value 3/2 :f64)))
  (ok (equalp (f64 #x4000000000000000) (to-wasm-value 2 :f64)) "integers are reals here")
  (ok (equalp (f32 #x80000000) (to-wasm-value -0.0 :f32)))
  (ok (typep (caught (to-wasm-value (f64 0) :f32)) 'wasm-value-error) "no wasm-float of the other kind")
  (ok (typep (caught (to-wasm-value "1.5" :f64)) 'wasm-value-error))
  (ok (typep (caught (to-wasm-value :nan :f64)) 'wasm-value-error) "keywords only through WASM-FLOAT"))

(deftest reference-values-convert
  (let ((h (host '() '() (lambda () (values))))
        (object (list 1 2)))
    (ok (eq :null (to-wasm-value :null :funcref)))
    (ok (eq :null (to-wasm-value :null :externref)))
    (ok (eq h (to-wasm-value h :funcref)) "a function extern is a funcref")
    (ok (eq object (to-wasm-value object :externref)) "any object is an externref, kept EQ")
    (ok (eql 1 (to-wasm-value 1 :externref)))
    (ok (eq h (to-wasm-value h (make-val-type :funcref))))
    (ok (typep (caught (to-wasm-value 5 :funcref)) 'wasm-value-error))
    (ok (typep (caught (to-wasm-value object :funcref)) 'wasm-value-error))
    (ok (typep (caught (to-wasm-value 1 :v256)) 'error) "an unknown type designator is an error")))

(deftest value-equality
  (ok (wasm-value-equal 1 1))
  (ng (wasm-value-equal 1 2))
  (ok (wasm-value-equal (f32 #x7FA00001) (f32 #x7FA00001)) "floats by bits, NaNs too")
  (ng (wasm-value-equal (f32 0) (f32 #x80000000)) "+0 and -0 differ")
  (ng (wasm-value-equal (f32 0) (f64 0)))
  (ok (wasm-value-equal :null :null))
  (let ((object (list 1)))
    (ok (wasm-value-equal object object))
    (ng (wasm-value-equal object (list 1)) "references by EQL")))

;;; WebAssembly 3.0 slice 5 (wasm-protocol#34): v128 values, one unsigned integer.

(deftest v128-values-convert
  (ok (eql 0 (to-wasm-value 0 :v128)))
  (ok (eql (1- (expt 2 128)) (to-wasm-value (1- (expt 2 128)) :v128)) "the unsigned range")
  (ok (eql #x0F0E0D0C0B0A09080706050403020100
           (to-wasm-value #x0F0E0D0C0B0A09080706050403020100 :v128)))
  (ok (eql (1- (expt 2 128)) (to-wasm-value -1 :v128)) "negative in: taken modulo 2^128")
  (ok (eql (expt 2 127) (to-wasm-value (- (expt 2 127)) :v128)) "down to -2^127")
  (ok (eql 5 (to-wasm-value 5 (make-val-type :v128))) "a val-type works as the type")
  (ok (eq :v128 (val-type-key (make-val-type :v128))))
  (dolist (value (list (expt 2 128) (1- (- (expt 2 127))) 1.0 1/2 (f32 0) (f64 0) :null "0"))
    (let ((c (caught (to-wasm-value value :v128))))
      (ok (typep c 'wasm-value-error) (format nil "~S as v128" value))
      (ok (and (typep c 'wasm-value-error)
               (starts-with "type mismatch" (wasm-value-error-message c))
               (eql value (wasm-value-error-value c)))))))

(deftest v128-value-equality
  (ok (wasm-value-equal (expt 2 127) (+ (expt 2 126) (expt 2 126))) "compared with =")
  (ok (wasm-value-equal (1- (expt 2 128)) (to-wasm-value -1 :v128)))
  (ng (wasm-value-equal (expt 2 127) (1+ (expt 2 127))))
  (ng (wasm-value-equal 0 (f32 0)) "a v128 zero is not a float zero"))

;;; WebAssembly 3.0 slice 4 (wasm-protocol#33): tags and exception objects.

(defun exnref-type ()
  "exnref, as the reader gives it for a param."
  (cdr (first (type-use-params
               (func-type-use (first (module-funcs (module-of "(module (func (param exnref)))"))))))))

(deftest host-tags
  (let ((tag (make-host-tag (list (make-val-type :i32) (make-val-type :f32))))
        (empty (make-host-tag '())))
    (ok (typep tag 'tag-extern))
    (ok (typep tag 'wasm-extern))
    (ok (eq :tag (extern-kind tag)) "extern-kind :tag")
    (ok (typep (extern-type tag) 'func-type) "extern-type: the tag's func-type")
    (ok (equal '(:i32 :f32) (first (type-signature (extern-type tag)))))
    (ok (null (func-type-results (extern-type tag))) "no results")
    (ok (null (func-type-params (extern-type empty))))
    (ng (eq empty (make-host-tag '())) "each call makes a fresh tag")))

(deftest exception-objects
  (let* ((tag (make-host-tag (list (make-val-type :i32) (make-val-type :f64))))
         (object (make-exception-object tag (list #xFFFFFFFF 2))))
    (ok (typep object 'exception-object))
    (ok (eq tag (exception-object-tag object)))
    (ok (equalp (list -1 (f64 #x4000000000000000)) (exception-object-values object))
        "values converted against the tag's params, as invoke gives them")
    (ok (typep (caught (make-exception-object tag '(1))) 'wasm-value-error) "arity")
    (ok (typep (caught (make-exception-object tag '(1.5 2))) 'wasm-value-error) "type")
    (ok (eq object (to-wasm-value object (exnref-type))) "an exception object is an exnref")
    (ok (eq :null (to-wasm-value :null (exnref-type))))
    (ok (typep (caught (to-wasm-value 5 (exnref-type))) 'wasm-value-error))
    (ok (typep (caught (to-wasm-value (make-host-tag '()) (exnref-type))) 'wasm-value-error)
        "a tag is not an exnref")))

(deftest throw-exception-from-lisp
  (let* ((tag (make-host-tag (list (make-val-type :i32))))
         (seen nil)
         (c (caught (handler-bind ((wasm-exception (lambda (c) (setf seen c))))
                      (throw-exception tag 42)))))
    (ok (typep c 'wasm-exception) "signalled with ERROR")
    (ok (eq c seen))
    (when (typep c 'wasm-exception)
      (ok (eq tag (wasm-exception-tag c)))
      (ok (equal '(42) (wasm-exception-values c)))
      (ok (typep (wasm-exception-object c) 'exception-object)))
    (ok (typep (caught (throw-exception tag)) 'wasm-value-error) "values checked against the params")))

;;; WebAssembly 3.0 slice 6 (wasm-protocol#35): GC references. Struct and array
;;; objects are made only by an engine: their behaviour is the backend's contract
;;; (wasm-backend-lisp#12); here the protocol's names, i31 objects and conversion.

(defun gc-ref-type (heap-type &optional (nullable t))
  (make-instance 'ref-type :nullable nullable :heap-type heap-type))

(deftest gc-object-protocol
  (dolist (class '(gc-struct gc-array i31))
    (ok (find-class class nil) (format nil "class ~(~A~)" class)))
  (dolist (name '(make-i31 i31-value gc-struct-type gc-struct-field gc-array-type
                  gc-array-length gc-array-element))
    (ok (fboundp name) (format nil "~(~A~)" name)))
  (ok (fboundp '(setf gc-struct-field)) "(setf gc-struct-field)")
  (ok (fboundp '(setf gc-array-element)) "(setf gc-array-element)"))

(deftest i31-objects
  (let ((i (make-i31 5)))
    (ok (typep i 'i31))
    (ok (eql 5 (i31-value i)))
    (ok (wasm-value-equal i i)))
  (ok (eql -1 (i31-value (make-i31 -1))) "the signed 31-bit value")
  (ok (eql (1- (expt 2 30)) (i31-value (make-i31 (1- (expt 2 30))))))
  (ok (eql (- (expt 2 30)) (i31-value (make-i31 (- (expt 2 30)))))))

(deftest gc-values-convert
  (let ((i (make-i31 7))
        (object (list 1 2)))
    (dolist (heap '(:any :eq :i31))
      (ok (eq i (to-wasm-value i (gc-ref-type heap))) (format nil "an i31 is a (ref null ~(~A~))" heap))
      (ok (eq :null (to-wasm-value :null (gc-ref-type heap)))))
    (ok (eq i (to-wasm-value i (gc-ref-type :i31 nil))) "(ref i31)")
    (ok (typep (caught (to-wasm-value :null (gc-ref-type :i31 nil))) 'wasm-value-error) "non-null")
    (ok (eq object (to-wasm-value object (gc-ref-type :any))) "a host object is an anyref, kept EQ")
    (ok (eql 3 (to-wasm-value 3 (gc-ref-type :any))) "any host object")
    (ok (typep (caught (to-wasm-value object (gc-ref-type :eq))) 'wasm-value-error) "a host object is not an eqref")
    (ok (typep (caught (to-wasm-value object (gc-ref-type :i31))) 'wasm-value-error))
    (ok (typep (caught (to-wasm-value 5 (gc-ref-type :i31))) 'wasm-value-error) "an integer is not an i31")
    (ok (typep (caught (to-wasm-value i (gc-ref-type :struct))) 'wasm-value-error) "an i31 is not a structref")
    (ok (typep (caught (to-wasm-value i (gc-ref-type :array))) 'wasm-value-error) "nor an arrayref")
    (dolist (heap '(:none :nofunc :noextern))
      (ok (eq :null (to-wasm-value :null (gc-ref-type heap))) (format nil "(ref null ~(~A~)): only null" heap)))
    (ok (typep (caught (to-wasm-value i (gc-ref-type :none))) 'wasm-value-error))
    (ok (typep (caught (to-wasm-value object (gc-ref-type :noextern))) 'wasm-value-error))
    (ok (eq i (to-wasm-value i :externref)) "extern.convert_any of an i31: the same object as an externref")
    (ok (typep (caught (to-wasm-value i :funcref)) 'wasm-value-error))))
