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

(defstruct (gc-struct (:constructor nil) (:copier nil))
  "Abstract: a struct (3.0 GC), a structref value compared with EQ. Engines
include it in their struct representation and implement GC-STRUCT-TYPE and
GC-STRUCT-FIELD.")

(defstruct (gc-array (:constructor nil) (:copier nil))
  "Abstract: an array (3.0 GC), an arrayref value compared with EQ. Engines
include it and implement GC-ARRAY-TYPE, GC-ARRAY-LENGTH and GC-ARRAY-ELEMENT.")

(defstruct (i31 (:constructor %make-i31 (bits)) (:copier nil))
  "An i31ref value: a 31-bit integer. Two are WASM-VALUE-EQUAL when their bits
are."
  (bits 0 :type (unsigned-byte 31) :read-only t))

(defun make-i31 (integer)
  "The i31 of INTEGER modulo 2^31 (ref.i31)."
  (check-type integer integer)
  (%make-i31 (ldb (byte 31 0) integer)))

(defun i31-value (i31)
  "The signed 31-bit value of I31 (i31.get_s); its unsigned one is (LDB (BYTE 31
0) value)."
  (wasm-signed (i31-bits i31) 31))

(defgeneric gc-struct-type (struct)
  (:documentation "The type-def of STRUCT, a gc-struct (its defining module's)."))

(defgeneric gc-struct-field (struct index)
  (:documentation "The wasm value of field INDEX of STRUCT (a packed field unsigned)."))

(defgeneric (setf gc-struct-field) (value struct index)
  (:documentation "Set field INDEX of STRUCT to the wasm value VALUE."))

(defgeneric gc-array-type (array)
  (:documentation "The type-def of ARRAY, a gc-array."))

(defgeneric gc-array-length (array)
  (:documentation "The number of elements of ARRAY."))

(defgeneric gc-array-element (array index)
  (:documentation "The wasm value of element INDEX of ARRAY (packed: unsigned)."))

(defgeneric (setf gc-array-element) (value array index)
  (:documentation "Set element INDEX of ARRAY to the wasm value VALUE."))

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

(defmethod value-type-identity ((function function-extern))
  (extern-type-identity function))

(defun value-heap-type (value)
  "The heap type of non-null VALUE: its identity, else the abstract heap type of
its class; a host object is :any."
  (or (value-type-identity value)
      (typecase value
        (i31 :i31)
        (gc-struct :struct)
        (gc-array :array)
        (function-extern :func)
        (exception-object :exn)
        (t :any))))

(defun ref-value-matches-p (value heap)
  "Non-null Lisp VALUE is a reference of heap type HEAP (an abstract heap type
keyword or a canonical-type). Any value is an externref; otherwise VALUE's
identity (VALUE-TYPE-IDENTITY), an i31, an engine's GC object or function, an
exception, or a host object as :any, against the heap-type order."
  (case heap
    (:extern t)
    ((:none :nofunc :noextern :noexn :bot) nil)
    (t (heap-type-subtype-p (value-heap-type value) heap))))

(defun value-ref-kind (value)
  "The composite kind (:func, :struct or :array) of a function, struct or array
VALUE, else NIL."
  (typecase value
    (function-extern :func)
    (gc-struct :struct)
    (gc-array :array)))

(defun ref-value-fits-p (value heap &optional context)
  "Non-null VALUE is a reference of heap type HEAP, a keyword or a type index.
A type index is read in CONTEXT (a wasm-module or a vector of type-defs): VALUE
with an identity (VALUE-TYPE-IDENTITY) must match it, one without must be of its
kind. With no CONTEXT, or an index CONTEXT does not define, any function, struct
or array fits: its exact type is the engine's to check."
  (if (typep heap 'idx)
      (let ((target (and context (heap-identity heap context))))
        (cond ((null target) (and (value-ref-kind value) t))
              ((value-type-identity value) (ref-value-matches-p value target))
              (t (eq (value-ref-kind value) (canonical-type-kind target)))))
      (ref-value-matches-p value heap)))

(defun to-wasm-value (value type &optional context)
  "VALUE as a wasm value of TYPE (a val-type or :i32 :i64 :f32 :f64 :v128
:funcref :externref :exnref). A v128 is one unsigned integer below 2^128, lane 0
in the low bits; integers down to -2^127 are taken modulo 2^128. An exnref is
:null or an exception-object. CONTEXT (a wasm-module or a vector of type-defs)
is where a type index in TYPE is defined; without it a concrete reference type
takes any function, struct or array (REF-VALUE-FITS-P). Signals
wasm-value-error when VALUE does not fit; an unknown designator is an error."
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
         (if (eq value :null)
             (if (ref-type-nullable vt) value (type-mismatch))
             (if (ref-value-fits-p value (ref-type-heap-type vt) context)
                 value
                 (type-mismatch))))))))

(defun to-wasm-values (values types &key context (noun "value"))
  "VALUES, a list of Lisp values, as a fresh list of wasm values of TYPES, one per
type (TO-WASM-VALUE, with CONTEXT). Signals wasm-value-error: \"arity mismatch\"
for another number of values (NOUN names them in the message) or no list,
\"type mismatch\" for a value that does not fit."
  (let ((count (if (listp values) (length values) 0)))
    (unless (and (listp values) (= count (length types)))
      (error 'wasm-value-error
             :value values
             :message (format nil "arity mismatch: ~D ~A~P, expected ~D"
                              count noun count (length types))))
    (mapcar (lambda (value type) (to-wasm-value value type context)) values types)))

(defun wasm-value-equal (a b)
  "Integers by =, wasm-floats by kind and bits, i31s by value, everything else
by EQL."
  (cond ((and (integerp a) (integerp b)) (= a b))
        ((and (wasm-float-p a) (wasm-float-p b))
         (and (eq (wasm-float-kind a) (wasm-float-kind b))
              (= (wasm-float-bits a) (wasm-float-bits b))))
        ((and (i31-p a) (i31-p b)) (= (i31-bits a) (i31-bits b)))
        (t (eql a b))))
