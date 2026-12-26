(in-package #:wasm-protocol)

;;; Octet output, octet input with offsets, LEB128 (encoding-protocol's, with
;;; the WebAssembly error messages) and the byte tables of the binary format.

;;; Output: an adjustable octet vector with a fill pointer.

(defun make-sink ()
  (make-array 64 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))

(defun out-byte (sink byte)
  (vector-push-extend byte sink))

(defun out-bytes (sink octets)
  (loop for b across octets do (vector-push-extend b sink)))

(defun out-u (sink n)
  "N as unsigned LEB128, minimal."
  (encoding-protocol:encode-uleb128 n :into sink))

(defun out-s (sink n)
  "N as signed LEB128, minimal."
  (encoding-protocol:encode-sleb128 n :into sink))

(defun out-fixed (sink value nbytes)
  "VALUE (an unsigned bit pattern) little-endian in NBYTES octets."
  (dotimes (i nbytes)
    (out-byte sink (ldb (byte 8 (* 8 i)) value))))

(defun out-sized (sink content)
  "CONTENT (an octet vector) preceded by its length."
  (out-u sink (length content))
  (out-bytes sink content))

(defun sink-octets (sink)
  (let ((out (make-array (length sink) :element-type '(unsigned-byte 8))))
    (replace out sink)
    out))

;;; Input: a cursor over a simple octet vector. END bounds the current section
;;; or item; reads past it signal at the read position.

(defstruct (bin-cur (:constructor make-bin-cur (octets pos end)))
  (octets (make-array 0 :element-type '(unsigned-byte 8))
   :type (simple-array (unsigned-byte 8) (*)))
  (pos 0 :type fixnum)
  (end 0 :type fixnum))

(defvar *custom-section-name* nil
  "Name of the custom section being decoded (name or comments), or NIL.")

(defun binary-error (cur offset control &rest args)
  "Signal WASM-BINARY-ERROR (or WASM-CUSTOM-SECTION-ERROR inside a known custom
section) at OFFSET, clamped to the input length."
  (let ((offset (min offset (length (bin-cur-octets cur))))
        (message (apply #'format nil control args)))
    (if *custom-section-name*
        (error 'wasm-custom-section-error :offset offset :message message
                                          :name *custom-section-name*)
        (error 'wasm-binary-error :offset offset :message message))))

(defun at-end-p (cur)
  (>= (bin-cur-pos cur) (bin-cur-end cur)))

(defun in-u8 (cur)
  (let ((pos (bin-cur-pos cur)))
    (when (>= pos (bin-cur-end cur))
      (binary-error cur pos (if (< (bin-cur-end cur) (length (bin-cur-octets cur)))
                                "unexpected end of section or function"
                                "unexpected end")))
    (setf (bin-cur-pos cur) (1+ pos))
    (aref (bin-cur-octets cur) pos)))

(defun peek-u8 (cur)
  (if (at-end-p cur) nil (aref (bin-cur-octets cur) (bin-cur-pos cur))))

(defun in-leb (cur bits signed)
  "An integer of BITS bits as (signed) LEB128, with the spec's length limit and
unused-bit rules. Errors carry the spec's messages at the integer's offset."
  (let ((octets (bin-cur-octets cur))
        (end (bin-cur-end cur)))
    (handler-case
        (multiple-value-bind (value next)
            (if signed
                (encoding-protocol:decode-sleb128 octets (bin-cur-pos cur) :end end :bits bits)
                (encoding-protocol:decode-uleb128 octets (bin-cur-pos cur) :end end :bits bits))
          (setf (bin-cur-pos cur) next)
          value)
      (encoding-protocol:leb128-decode-error (e)
        (let ((start (encoding-protocol:leb128-decode-error-position e)))
          (etypecase e
            (encoding-protocol:leb128-too-long
             (binary-error cur start "integer representation too long"))
            (encoding-protocol:leb128-too-large
             (binary-error cur start "integer too large"))
            (encoding-protocol:leb128-truncated
             (binary-error cur start (if (< end (length octets))
                                         "unexpected end of section or function"
                                         "unexpected end")))))))))

(defun in-u32 (cur) (in-leb cur 32 nil))

(defun in-u64 (cur) (in-leb cur 64 nil))

(defparameter *limits-flags*
  '((#x00 :i32 nil) (#x01 :i32 t) (#x04 :i64 nil) (#x05 :i64 t))
  "Limits flag byte -> address type and whether a maximum follows. Any other
flag (the shared bit 0x02 among them) is malformed.")

(defun in-fixed (cur nbytes)
  (let ((value 0))
    (dotimes (i nbytes value)
      (setf value (logior value (ash (in-u8 cur) (* 8 i)))))))

(defun in-octets (cur n)
  "A fresh simple octet vector of the next N octets."
  (let ((pos (bin-cur-pos cur)))
    (when (> (+ pos n) (bin-cur-end cur))
      (binary-error cur pos "unexpected end of section or function"))
    (setf (bin-cur-pos cur) (+ pos n))
    (subseq (bin-cur-octets cur) pos (+ pos n))))

(defun in-name (cur)
  "A name: u32 length, then strict UTF-8. An error is at the first bad octet."
  (let* ((length (in-u32 cur))
         (start (bin-cur-pos cur)))
    (handler-case (encoding-protocol:decode-utf-8-strict (in-octets cur length))
      (encoding-protocol:encoding-decode-error (c)
        (binary-error cur (+ start (or (encoding-protocol:encoding-decode-error-position c) 0))
                      "malformed UTF-8 encoding")))))

;;; Byte tables (data keyed by byte: 3.0 adds entries).

(defparameter *opcodes*
  '(("unreachable" #x00) ("nop" #x01) ("block" #x02) ("loop" #x03) ("if" #x04)
    ("throw" #x08)
    ("throw_ref" #x0A)
    ("br" #x0C) ("br_if" #x0D) ("br_table" #x0E) ("return" #x0F)
    ("call" #x10) ("call_indirect" #x11)
    ("return_call" #x12)
    ("return_call_indirect" #x13)
    ("call_ref" #x14)
    ("return_call_ref" #x15)
    ("drop" #x1A) ("select" #x1B)
    ("try_table" #x1F)
    ("local.get" #x20) ("local.set" #x21) ("local.tee" #x22)
    ("global.get" #x23) ("global.set" #x24) ("table.get" #x25) ("table.set" #x26)
    ("i32.load" #x28) ("i64.load" #x29) ("f32.load" #x2A) ("f64.load" #x2B)
    ("i32.load8_s" #x2C) ("i32.load8_u" #x2D) ("i32.load16_s" #x2E) ("i32.load16_u" #x2F)
    ("i64.load8_s" #x30) ("i64.load8_u" #x31) ("i64.load16_s" #x32) ("i64.load16_u" #x33)
    ("i64.load32_s" #x34) ("i64.load32_u" #x35)
    ("i32.store" #x36) ("i64.store" #x37) ("f32.store" #x38) ("f64.store" #x39)
    ("i32.store8" #x3A) ("i32.store16" #x3B) ("i64.store8" #x3C) ("i64.store16" #x3D)
    ("i64.store32" #x3E) ("memory.size" #x3F) ("memory.grow" #x40)
    ("i32.const" #x41) ("i64.const" #x42) ("f32.const" #x43) ("f64.const" #x44)
    ("i32.eqz" #x45) ("i32.eq" #x46) ("i32.ne" #x47) ("i32.lt_s" #x48) ("i32.lt_u" #x49)
    ("i32.gt_s" #x4A) ("i32.gt_u" #x4B) ("i32.le_s" #x4C) ("i32.le_u" #x4D)
    ("i32.ge_s" #x4E) ("i32.ge_u" #x4F)
    ("i64.eqz" #x50) ("i64.eq" #x51) ("i64.ne" #x52) ("i64.lt_s" #x53) ("i64.lt_u" #x54)
    ("i64.gt_s" #x55) ("i64.gt_u" #x56) ("i64.le_s" #x57) ("i64.le_u" #x58)
    ("i64.ge_s" #x59) ("i64.ge_u" #x5A)
    ("f32.eq" #x5B) ("f32.ne" #x5C) ("f32.lt" #x5D) ("f32.gt" #x5E) ("f32.le" #x5F)
    ("f32.ge" #x60)
    ("f64.eq" #x61) ("f64.ne" #x62) ("f64.lt" #x63) ("f64.gt" #x64) ("f64.le" #x65)
    ("f64.ge" #x66)
    ("i32.clz" #x67) ("i32.ctz" #x68) ("i32.popcnt" #x69) ("i32.add" #x6A)
    ("i32.sub" #x6B) ("i32.mul" #x6C) ("i32.div_s" #x6D) ("i32.div_u" #x6E)
    ("i32.rem_s" #x6F) ("i32.rem_u" #x70) ("i32.and" #x71) ("i32.or" #x72)
    ("i32.xor" #x73) ("i32.shl" #x74) ("i32.shr_s" #x75) ("i32.shr_u" #x76)
    ("i32.rotl" #x77) ("i32.rotr" #x78)
    ("i64.clz" #x79) ("i64.ctz" #x7A) ("i64.popcnt" #x7B) ("i64.add" #x7C)
    ("i64.sub" #x7D) ("i64.mul" #x7E) ("i64.div_s" #x7F) ("i64.div_u" #x80)
    ("i64.rem_s" #x81) ("i64.rem_u" #x82) ("i64.and" #x83) ("i64.or" #x84)
    ("i64.xor" #x85) ("i64.shl" #x86) ("i64.shr_s" #x87) ("i64.shr_u" #x88)
    ("i64.rotl" #x89) ("i64.rotr" #x8A)
    ("f32.abs" #x8B) ("f32.neg" #x8C) ("f32.ceil" #x8D) ("f32.floor" #x8E)
    ("f32.trunc" #x8F) ("f32.nearest" #x90) ("f32.sqrt" #x91) ("f32.add" #x92)
    ("f32.sub" #x93) ("f32.mul" #x94) ("f32.div" #x95) ("f32.min" #x96)
    ("f32.max" #x97) ("f32.copysign" #x98)
    ("f64.abs" #x99) ("f64.neg" #x9A) ("f64.ceil" #x9B) ("f64.floor" #x9C)
    ("f64.trunc" #x9D) ("f64.nearest" #x9E) ("f64.sqrt" #x9F) ("f64.add" #xA0)
    ("f64.sub" #xA1) ("f64.mul" #xA2) ("f64.div" #xA3) ("f64.min" #xA4)
    ("f64.max" #xA5) ("f64.copysign" #xA6)
    ("i32.wrap_i64" #xA7) ("i32.trunc_f32_s" #xA8) ("i32.trunc_f32_u" #xA9)
    ("i32.trunc_f64_s" #xAA) ("i32.trunc_f64_u" #xAB) ("i64.extend_i32_s" #xAC)
    ("i64.extend_i32_u" #xAD) ("i64.trunc_f32_s" #xAE) ("i64.trunc_f32_u" #xAF)
    ("i64.trunc_f64_s" #xB0) ("i64.trunc_f64_u" #xB1) ("f32.convert_i32_s" #xB2)
    ("f32.convert_i32_u" #xB3) ("f32.convert_i64_s" #xB4) ("f32.convert_i64_u" #xB5)
    ("f32.demote_f64" #xB6) ("f64.convert_i32_s" #xB7) ("f64.convert_i32_u" #xB8)
    ("f64.convert_i64_s" #xB9) ("f64.convert_i64_u" #xBA) ("f64.promote_f32" #xBB)
    ("i32.reinterpret_f32" #xBC) ("i64.reinterpret_f64" #xBD)
    ("f32.reinterpret_i32" #xBE) ("f64.reinterpret_i64" #xBF)
    ("i32.extend8_s" #xC0) ("i32.extend16_s" #xC1) ("i64.extend8_s" #xC2)
    ("i64.extend16_s" #xC3) ("i64.extend32_s" #xC4)
    ("ref.null" #xD0) ("ref.is_null" #xD1) ("ref.func" #xD2)
    ("ref.eq" #xD3)
    ("ref.as_non_null" #xD4)
    ("br_on_null" #xD5)
    ("br_on_non_null" #xD6)
    ("i32.trunc_sat_f32_s" #xFC 0) ("i32.trunc_sat_f32_u" #xFC 1)
    ("i32.trunc_sat_f64_s" #xFC 2) ("i32.trunc_sat_f64_u" #xFC 3)
    ("i64.trunc_sat_f32_s" #xFC 4) ("i64.trunc_sat_f32_u" #xFC 5)
    ("i64.trunc_sat_f64_s" #xFC 6) ("i64.trunc_sat_f64_u" #xFC 7)
    ("memory.init" #xFC 8) ("data.drop" #xFC 9) ("memory.copy" #xFC 10)
    ("memory.fill" #xFC 11) ("table.init" #xFC 12) ("elem.drop" #xFC 13)
    ("table.copy" #xFC 14) ("table.grow" #xFC 15) ("table.size" #xFC 16)
    ("table.fill" #xFC 17))
  "Mnemonic, opcode byte and, after the 0xFC prefix, the u32 sub-opcode.")

(defparameter *gc-ops*
  '((0 "struct.new") (1 "struct.new_default") (2 "struct.get") (3 "struct.get_s")
    (4 "struct.get_u") (5 "struct.set") (6 "array.new") (7 "array.new_default")
    (8 "array.new_fixed") (9 "array.new_data") (10 "array.new_elem") (11 "array.get")
    (12 "array.get_s") (13 "array.get_u") (14 "array.set") (15 "array.len")
    (16 "array.fill") (17 "array.copy") (18 "array.init_data") (19 "array.init_elem")
    (20 "ref.test") (22 "ref.cast") (24 "br_on_cast") (25 "br_on_cast_fail")
    (26 "any.convert_extern") (27 "extern.convert_any") (28 "ref.i31") (29 "i31.get_s")
    (30 "i31.get_u"))
  "GC instructions: 0xFB sub-opcode and mnemonic. ref.test and ref.cast are listed
at their non-null opcode; the nullable form is the next one.")

(defvar *opcode-by-op* (make-hash-table :test 'eq)
  "Op keyword -> (byte . sub-opcode or NIL).")
(defvar *op-by-byte* (make-array 256 :initial-element nil)
  "Opcode byte -> op-info, for one-byte opcodes.")
(defvar *op-by-fc* (make-hash-table)
  "0xFC sub-opcode -> op-info.")

(defvar *op-by-fd* (make-hash-table)
  "0xFD (SIMD) sub-opcode -> op-info.")

(defvar *op-by-fb* (make-hash-table)
  "0xFB (GC) sub-opcode -> op-info.")

(defun build-opcode-tables ()
  (clrhash *opcode-by-op*)
  (clrhash *op-by-fc*)
  (clrhash *op-by-fd*)
  (clrhash *op-by-fb*)
  (fill *op-by-byte* nil)
  (loop for (name byte sub) in *opcodes*
        for info = (or (find-op name) (error "No op ~A in the op table." name))
        do (setf (gethash (op-info-keyword info) *opcode-by-op*) (cons byte sub))
           (if sub
               (setf (gethash sub *op-by-fc*) info)
               (setf (aref *op-by-byte* byte) info)))
  (loop for (sub name) in *simd-ops*
        for info = (or (find-op name) (error "No op ~A in the op table." name))
        do (setf (gethash (op-info-keyword info) *opcode-by-op*) (cons #xFD sub)
                 (gethash sub *op-by-fd*) info))
  (loop for (sub name) in *gc-ops*
        for info = (or (find-op name) (error "No op ~A in the op table." name))
        do (setf (gethash (op-info-keyword info) *opcode-by-op*) (cons #xFB sub)
                 (gethash sub *op-by-fb*) info)
           (when (eq (op-info-imm info) :ref-type)
             (setf (gethash (1+ sub) *op-by-fb*) info)))
  (maphash (lambda (keyword info)
             (unless (or (gethash keyword *opcode-by-op*)
                         (member (op-info-imm info) '(:ref-extern :wast-pattern)))
               (error "No opcode for ~A." keyword)))
           *ops-by-keyword*)
  (hash-table-count *opcode-by-op*))

(build-opcode-tables)

(defparameter *section-ids*
  #(:custom :type :import :func :table :memory :global :export :start :elem :code :data
    :datacount :tag)
  "Section keyword by section id.")

(defparameter *section-slots*
  '(:type :import :func :table :memory :tag :global :export :start :elem :datacount :code
    :data)
  "Standard sections in the order they must appear.")

(defparameter *val-type-bytes*
  '((#x7F . :i32) (#x7E . :i64) (#x7D . :f32) (#x7C . :f64) (#x7B . :v128)
    (#x70 . :funcref) (#x6F . :externref) (#x69 . :exnref))
  "Value type byte -> make-val-type designator.")

(defparameter *heap-type-bytes*
  '((#x70 . :func) (#x6F . :extern) (#x69 . :exn) (#x6E . :any) (#x6D . :eq) (#x6C . :i31)
    (#x6B . :struct) (#x6A . :array) (#x71 . :none) (#x73 . :nofunc) (#x72 . :noextern)
    (#x74 . :noexn))
  "Abstract heap type byte -> heap type keyword. As a value type, the byte alone
is the nullable reference.")

(defparameter *kind-bytes* '((0 . :func) (1 . :table) (2 . :memory) (3 . :global) (4 . :tag)))

(defparameter *comment-section-bytes*
  '((:custom . 0) (:type . 1) (:import . 2) (:func . 3) (:table . 4) (:memory . 5)
    (:global . 6) (:export . 7) (:start . 8) (:elem . 9) (:data . #x0B) (:tag . #x0D))
  "Section bytes of the cl-stack.comments layout.")

(defun val-type-designator (type)
  "The make-val-type designator of TYPE, or NIL when 2.0 has no encoding."
  (typecase type
    (num-type (num-type-kind type))
    (ref-type (and (ref-type-nullable type)
                   (case (ref-type-heap-type type)
                     (:func :funcref)
                     (:extern :externref)
                     (:exn :exnref))))))
