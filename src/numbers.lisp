(in-package #:wasm-protocol)

;;; Spec number syntax. Integers are exact; floats become IEEE bit patterns
;;; through exact rationals, never host floats.

(defun scan-digits (text pos radix)
  "Read digits of RADIX from TEXT at POS with single _ between digits.
Returns the value, the index after the digits and the digit count, or NIL."
  (let ((n (length text))
        (value 0)
        (count 0)
        (i pos))
    (loop
      (when (>= i n) (return))
      (let* ((c (char text i))
             (d (digit-char-p c radix)))
        (cond (d (setf value (+ (* value radix) d))
                 (incf count)
                 (incf i))
              ((and (char= c #\_) (plusp count) (< (1+ i) n)
                    (digit-char-p (char text (1+ i)) radix))
               (incf i))
              (t (return)))))
    (if (plusp count) (values value i count) nil)))

(defun parse-unsigned (text &optional (start 0))
  "The value of TEXT[START..] as num or 0x hexnum, or NIL."
  (let ((n (length text)))
    (multiple-value-bind (radix pos)
        (if (and (< (1+ start) n) (char= (char text start) #\0)
                 (char= (char text (1+ start)) #\x))
            (values 16 (+ start 2))
            (values 10 start))
      (multiple-value-bind (value end) (scan-digits text pos radix)
        (and value (= end n) value)))))

(defun parse-integer-text (text)
  "Values: the integer TEXT denotes (sign applied) and whether a sign was written,
or NIL when TEXT is not integer syntax."
  (if (zerop (length text))
      nil
      (let ((c (char text 0)))
        (if (or (char= c #\+) (char= c #\-))
            (let ((value (parse-unsigned text 1)))
              (and value (values (if (char= c #\-) (- value) value) t)))
            (let ((value (parse-unsigned text 0)))
              (and value (values value nil)))))))

(defun parse-u32-text (text)
  "TEXT as an unsigned 32-bit integer, or NIL."
  (multiple-value-bind (value signed) (parse-integer-text text)
    (and value (not signed) (< value (expt 2 32)) value)))

(defun parse-u64-text (text)
  "TEXT as an unsigned 64-bit integer, or NIL."
  (multiple-value-bind (value signed) (parse-integer-text text)
    (and value (not signed) (< value (expt 2 64)) value)))

(defun parse-int-const (text bits)
  "TEXT as an iBITS constant, stored signed, or NIL."
  (multiple-value-bind (value signed) (parse-integer-text text)
    (cond ((null value) nil)
          (signed (and (<= (- (expt 2 (1- bits))) value (1- (expt 2 (1- bits))))
                       value))
          ((< value (expt 2 bits))
           (if (>= value (expt 2 (1- bits))) (- value (expt 2 bits)) value))
          (t nil))))

;;; Floats

(defun float-format (bits)
  "Precision (with the implicit bit) and exponent width for BITS 32 or 64."
  (ecase bits (32 (values 24 8)) (64 (values 53 11))))

(defun float-sign-bit (bits) (ash 1 (1- bits)))

(defun float-inf-bits (bits)
  (multiple-value-bind (p ebits) (float-format bits)
    (ash (1- (ash 1 ebits)) (1- p))))

(defun rational->float-bits (r bits)
  "Bits of the positive rational R rounded to nearest-even, or NIL on overflow."
  (multiple-value-bind (p ebits) (float-format bits)
    (let* ((bias (1- (ash 1 (1- ebits))))
           (emin (- 1 bias))
           (emax bias))
      (if (zerop r)
          0
          (let* ((e0 (- (integer-length (numerator r)) (integer-length (denominator r))))
                 (e (if (< r (expt 2 e0)) (1- e0) e0))
                 (e (max e emin))
                 (m (round (* r (expt 2 (- (1- p) e))))))
            (when (= m (ash 1 p))
              (setf m (ash m -1))
              (incf e))
            (if (> e emax)
                nil
                (logior (ash (if (logbitp (1- p) m) (+ e bias) 0) (1- p))
                        (ldb (byte (1- p) 0) m))))))))

(defun parse-float-magnitude (text start bits)
  "Bits (sign clear) of the fNmag TEXT[START..], or NIL when malformed."
  (multiple-value-bind (p ebits) (float-format bits)
    (declare (ignore ebits))
    (let ((n (length text))
          (rest (subseq text start)))
      (cond
        ((string= rest "inf") (float-inf-bits bits))
        ((string= rest "nan") (logior (float-inf-bits bits) (ash 1 (- p 2))))
        ((and (> (length rest) 6) (string= rest "nan:0x" :end1 6))
         (multiple-value-bind (payload end) (scan-digits rest 6 16)
           (and payload (= end (length rest))
                (< 0 payload (ash 1 (1- p)))
                (logior (float-inf-bits bits) payload))))
        ((and (< (1+ start) n) (char= (char text start) #\0)
              (char= (char text (1+ start)) #\x))
         (parse-float-body text (+ start 2) 16 bits))
        (t (parse-float-body text start 10 bits))))))

(defun parse-float-body (text pos radix bits)
  (let ((n (length text))
        (frac 0)
        (frac-digits 0)
        (exponent 0))
    (multiple-value-bind (int i) (scan-digits text pos radix)
      (unless int (return-from parse-float-body nil))
      (when (and (< i n) (char= (char text i) #\.))
        (incf i)
        (multiple-value-bind (f j count) (scan-digits text i radix)
          (when f (setf frac f frac-digits count i j))))
      (when (< i n)
        (let ((c (char-downcase (char text i))))
          (unless (char= c (if (= radix 16) #\p #\e))
            (return-from parse-float-body nil))
          (incf i)
          (let ((sign 1))
            (when (and (< i n) (member (char text i) '(#\+ #\-)))
              (when (char= (char text i) #\-) (setf sign -1))
              (incf i))
            (multiple-value-bind (e j) (scan-digits text i 10)
              (unless (and e (= j n)) (return-from parse-float-body nil))
              (setf exponent (* sign e) i j)))))
      (unless (= i n) (return-from parse-float-body nil))
      (let ((mantissa (+ (* int (expt radix frac-digits)) frac)))
        (if (zerop mantissa)
            0
            (if (= radix 16)
                ;; mantissa * 2^(exponent - 4*frac-digits)
                (let* ((e (- exponent (* 4 frac-digits)))
                       (top (+ (integer-length mantissa) e)))
                  (cond ((> top 1100) nil)
                        ((< top -1200) 0)
                        (t (rational->float-bits (* mantissa (expt 2 e)) bits))))
                ;; mantissa * 10^(exponent - frac-digits)
                (let* ((e (- exponent frac-digits))
                       (digits (length (princ-to-string mantissa)))
                       (top (+ digits e)))
                  (cond ((> top 400) nil)
                        ((< top -400) 0)
                        (t (rational->float-bits (* mantissa (expt 10 e)) bits))))))))))

(defun parse-float-const (text bits)
  "TEXT as an fBITS constant: the IEEE bit pattern, or NIL when malformed."
  (if (zerop (length text))
      nil
      (let* ((c (char text 0))
             (signed (or (char= c #\+) (char= c #\-)))
             (magnitude (parse-float-magnitude text (if signed 1 0) bits)))
        (and magnitude
             (if (char= c #\-)
                 (logior magnitude (float-sign-bit bits))
                 magnitude)))))

(defun float-bits-text (value bits)
  "Spec text that reads back to the fBITS bit pattern VALUE."
  (multiple-value-bind (p ebits) (float-format bits)
    (let* ((mbits (1- p))
           (negative (logbitp (1- bits) value))
           (exp-field (ldb (byte ebits mbits) value))
           (mant (ldb (byte mbits 0) value))
           (bias (1- (ash 1 (1- ebits))))
           (sign (if negative "-" "")))
      (cond ((= exp-field (1- (ash 1 ebits)))
             (if (zerop mant)
                 (format nil "~Ainf" sign)
                 (format nil "~Anan:0x~(~X~)" sign mant)))
            ((and (zerop exp-field) (zerop mant))
             (format nil "~A0x0p+0" sign))
            (t
             (let* ((nibbles (ceiling mbits 4))
                    (frac (ash mant (- (* 4 nibbles) mbits)))
                    (digits (string-right-trim
                             "0" (format nil "~(~v,'0X~)" nibbles frac)))
                    (lead (if (zerop exp-field) 0 1))
                    (e (if (zerop exp-field) (- 1 bias) (- exp-field bias))))
               (format nil "~A0x~D~:[.~A~;~*~]p~:[~;+~]~D"
                       sign lead (zerop (length digits)) digits (>= e 0) e)))))))
