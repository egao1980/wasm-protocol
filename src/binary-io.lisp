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
