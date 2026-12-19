(in-package #:wasm-protocol)

;;; Slice 4: values crossing between Lisp and wasm (wasm-float, to-wasm-value,
;;; wasm-value-equal, wasm-signed / wasm-unsigned). Contract stub: to implement.

;;; Externs: values too (a funcref is a function extern), so they come first.

(defclass wasm-extern () ()
  (:documentation "Abstract: something an instance exports or imports. Engines subclass
the kinds below."))

(defclass function-extern (wasm-extern) ()
  (:documentation "A function: an instance's or a host function."))

(defclass global-extern (wasm-extern) ()
  (:documentation "A global variable."))

(defclass memory-extern (wasm-extern) ()
  (:documentation "A linear memory."))

(defclass table-extern (wasm-extern) ()
  (:documentation "A table of references."))

(defclass tag-extern (wasm-extern)
  ((type :initarg :type :reader tag-extern-func-type)
   (name :initarg :name :initform nil :reader tag-extern-name))
  (:documentation "A tag (3.0 exceptions): an identity, compared with EQ, and TYPE, a
func-type with no results. NAME (\"e\" for $e, or NIL) is for reports. Hosts and
engines make one with MAKE-HOST-TAG; engines may subclass it."))

(defclass exception-object ()
  ((tag :initarg :tag :reader exception-object-tag)
   (payload :initarg :values :reader exception-object-values))
  (:documentation "An exception (an exnref value): TAG, a tag-extern, and VALUES, the
payload as wasm values for the tag's params (as INVOKE gives them). Compared with
EQ. Made with MAKE-EXCEPTION-OBJECT."))

(defmethod print-object ((object tag-extern) stream)
  (print-unreadable-object (object stream :type t :identity (null (tag-extern-name object)))
    (format stream "~@[$~A~]" (tag-extern-name object))))

;;; Floats as bit patterns

(defstruct (wasm-float (:constructor make-wasm-float (kind bits))
                       (:predicate wasm-float-p)
                       (:copier nil))
  "A wasm float: KIND :f32 or :f64, BITS the IEEE pattern as an unsigned integer.
Two are EQUALP exactly when kind and bits are equal."
  (kind :f32 :read-only t)
  (bits 0 :read-only t))

(defun float-kind-width (kind)
  (ecase kind (:f32 32) (:f64 64)))

(defun quiet-nan-bit (width)
  (ash 1 (- (float-format width) 2)))

(defun host-float-nan-p (x)
  (and (floatp x) (/= x x)))

(defun host-float-infinite-p (x)
  (and (floatp x) (not (host-float-nan-p x))
       (> (abs x) most-positive-long-float)))

(defun wasm-float (kind number)
  "A wasm-float of KIND (:f32 or :f64) from NUMBER: a real, rounded to nearest-even
from its exact rational value (overflow gives infinity, a float -0.0 stays negative
zero), or :infinity, :-infinity, :nan (the canonical NaN)."
  (let* ((width (float-kind-width kind))
         (inf (float-inf-bits width))
         (sign (float-sign-bit width)))
    (make-wasm-float
     kind
     (case number
       (:infinity inf)
       (:-infinity (logior sign inf))
       (:nan (logior inf (quiet-nan-bit width)))
       (t
        (check-type number real)
        (when (host-float-nan-p number)
          (error 'wasm-value-error :message "type mismatch: a host NaN; use :nan"
                                   :value number :type (designator-type kind)))
        (let ((negative (if (floatp number) (minusp (float-sign number)) (minusp number)))
              (magnitude (if (host-float-infinite-p number)
                             inf
                             (or (rational->float-bits (abs (rational number)) width) inf))))
          (if negative (logior sign magnitude) magnitude)))))))

(defun wasm-float-fields (float)
  "Values: precision P, negative-p, exponent field, fraction field, maximum exponent."
  (let ((width (float-kind-width (wasm-float-kind float)))
        (bits (wasm-float-bits float)))
    (multiple-value-bind (p ebits) (float-format width)
      (values p
              (logbitp (1- width) bits)
              (ldb (byte ebits (1- p)) bits)
              (ldb (byte (1- p) 0) bits)
              (1- (ash 1 ebits))))))

(defun wasm-float-number (float)
  "The host float of FLOAT when finite (-0.0 included), else :infinity, :-infinity
or :nan. No NaN ever passes through a host float."
  (multiple-value-bind (p negative exponent fraction emax) (wasm-float-fields float)
    (cond ((/= exponent emax)
           (let* ((one (if (eq (wasm-float-kind float) :f32) 1f0 1d0))
                  (bias (ash emax -1))
                  (mantissa (if (zerop exponent) fraction (logior fraction (ash 1 (1- p)))))
                  (magnitude (scale-float (float mantissa one)
                                          (- (max exponent 1) bias (1- p)))))
             (if negative (- magnitude) magnitude)))
          ((zerop fraction) (if negative :-infinity :infinity))
          (t :nan))))

(defun wasm-float-nan-p (float)
  "True when FLOAT is a NaN: exponent all ones, payload not zero."
  (multiple-value-bind (p negative exponent fraction emax) (wasm-float-fields float)
    (declare (ignore p negative))
    (and (= exponent emax) (/= fraction 0))))

(defun wasm-float-canonical-nan-p (float)
  "True when FLOAT is a canonical NaN: payload exactly the quiet bit (sign ignored)."
  (multiple-value-bind (p negative exponent fraction emax) (wasm-float-fields float)
    (declare (ignore negative))
    (and (= exponent emax) (= fraction (ash 1 (- p 2))))))

(defun wasm-float-arithmetic-nan-p (float)
  "True when FLOAT is an arithmetic NaN: the quiet bit set (sign ignored)."
  (multiple-value-bind (p negative exponent fraction emax) (wasm-float-fields float)
    (declare (ignore negative))
    (and (= exponent emax) (logbitp (- p 2) fraction))))

;;; Integers

(defun wasm-unsigned (integer bits)
  "INTEGER modulo 2^BITS, as an unsigned integer."
  (ldb (byte bits 0) integer))

(defun wasm-signed (integer bits)
  "INTEGER modulo 2^BITS, as a signed (two's complement) integer."
  (let ((u (ldb (byte bits 0) integer)))
    (if (logbitp (1- bits) u) (- u (ash 1 bits)) u)))

;;; Conversion

(defun to-wasm-value (value type)
  "VALUE as a wasm value of TYPE (a val-type or :i32 :i64 :f32 :f64 :v128
:funcref :externref :exnref). A v128 is one unsigned integer below 2^128, lane 0
in the low bits; integers down to -2^127 are taken modulo 2^128. An exnref is
:null or an exception-object. Signals wasm-value-error when VALUE does not fit;
an unknown designator is an error."
  (let ((vt (if (typep type 'val-type) type (designator-type type))))
    (flet ((type-mismatch ()
             (error 'wasm-value-error :message "type mismatch" :value value :type vt)))
      (etypecase vt
        (num-type
         (let ((kind (num-type-kind vt)))
           (ecase kind
             ((:i32 :i64)
              (let ((n (if (eq kind :i32) 32 64)))
                (if (and (integerp value)
                         (<= (- (ash 1 (1- n))) value (1- (ash 1 n))))
                    (wasm-signed value n)
                    (type-mismatch))))
             ((:f32 :f64)
              (cond ((wasm-float-p value)
                     (if (eq (wasm-float-kind value) kind) value (type-mismatch)))
                    ((and (realp value) (not (host-float-nan-p value)))
                     (wasm-float kind value))
                    (t (type-mismatch))))
             (:v128
              (if (and (integerp value) (<= (- (ash 1 127)) value (1- (ash 1 128))))
                  (ldb (byte 128 0) value)
                  (type-mismatch))))))
        (ref-type
         (cond ((eq value :null)
                (if (ref-type-nullable vt) value (type-mismatch)))
               ((eq (ref-type-heap-type vt) :exn)
                (if (typep value 'exception-object) value (type-mismatch)))
               ((eq (ref-type-heap-type vt) :extern) value)
               ;; :func or a type index: a function.
               ((typep value 'function-extern) value)
               (t (type-mismatch))))))))

(defun wasm-value-equal (a b)
  "Integers by =, wasm-floats by kind and bits, everything else by EQL."
  (cond ((and (integerp a) (integerp b)) (= a b))
        ((and (wasm-float-p a) (wasm-float-p b))
         (and (eq (wasm-float-kind a) (wasm-float-kind b))
              (= (wasm-float-bits a) (wasm-float-bits b))))
        (t (eql a b))))
