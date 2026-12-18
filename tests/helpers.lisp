(in-package #:wasm-protocol/tests)

(defun w (string)
  "WAT text from STRING, each backquote turned into a double quote."
  (substitute #\" #\` string))

(defun m (string)
  "Read STRING (backquotes as double quotes) as a module."
  (read-wat (w string)))

(defun same-p (a b)
  (wasm-equal (m a) (m b)))

(defun first-func (string)
  (first (module-funcs (m string))))

(defun ops (instructions)
  (mapcar #'instruction-op instructions))

(defun body-ops (string &optional (n 0))
  (ops (func-body (nth n (module-funcs (m string))))))

(defun whitespace-p (ch)
  (member ch '(#\Space #\Tab #\Newline #\Return #\Linefeed)))

(defun squash (string)
  "STRING with whitespace runs made one space, none after ( or before )."
  (let ((out (make-string-output-stream))
        (pending nil)
        (last nil))
    (loop for ch across string
          do (cond ((whitespace-p ch) (setf pending t))
                   (t (when (and pending last (char/= last #\() (char/= ch #\)))
                        (write-char #\Space out))
                      (setf pending nil last ch)
                      (write-char ch out))))
    (get-output-stream-string out)))

(defun printed (string &key (style :folded))
  (squash (write-wat (m string) :style style)))

(defun contains (needle haystack)
  (and (search needle haystack) t))

(defun round-trip-p (object style)
  (wasm-equal object (read-wat (write-wat object :style style))))

(defun syntax-error (thunk)
  "The WAT-SYNTAX-ERROR THUNK signals, or NIL."
  (handler-case (progn (funcall thunk) nil)
    (wat-syntax-error (c) c)))

(defmacro syntax-error-of (form)
  `(syntax-error (lambda () ,form)))

(defun bytes (&rest octets)
  (coerce octets '(vector (unsigned-byte 8))))

(defun vt (designator)
  (make-val-type designator))

(defun vt= (a designator)
  (wasm-equal a (vt designator)))

(defun fixture-files ()
  (sort (directory (merge-pathnames
                    (make-pathname :name :wild :type "wast")
                    (asdf:system-relative-pathname
                     "wasm-protocol" "tests/fixtures/spec/")))
        #'string< :key #'namestring))

(defun fixture (name)
  (asdf:system-relative-pathname
   "wasm-protocol" (concatenate 'string "tests/fixtures/spec/" name)))

;;; Binary format (slice 2)

(defun fixture-path (relative)
  "RELATIVE (a string) under tests/fixtures/."
  (asdf:system-relative-pathname
   "wasm-protocol" (concatenate 'string "tests/fixtures/" relative)))

(defun hex-octets (hex)
  "The octet vector HEX spells, two hex digits per octet."
  (let ((octets (make-array (floor (length hex) 2) :element-type '(unsigned-byte 8))))
    (dotimes (i (length octets) octets)
      (setf (aref octets i)
            (parse-integer hex :start (* 2 i) :end (+ 2 (* 2 i)) :radix 16)))))

(defun octets (&rest parts)
  "PARTS (octet vectors, strings as ASCII, or single octets) joined."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (dolist (part parts (coerce out '(simple-array (unsigned-byte 8) (*))))
      (etypecase part
        (integer (vector-push-extend part out))
        (string (loop for ch across part do (vector-push-extend (char-code ch) out)))
        (vector (loop for o across part do (vector-push-extend o out)))))))

(defparameter *header* (bytes 0 97 115 109 1 0 0 0)
  "Magic and version 1.")

(defun file-octets (pathname)
  (with-open-file (s pathname :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence octets s)
      octets)))

(defun curated-names ()
  "Names of the curated fixtures tests/fixtures/binary/*.wat, sorted."
  (sort (mapcar #'pathname-name
                (directory (merge-pathnames (make-pathname :name :wild :type "wat")
                                            (fixture-path "binary/"))))
        #'string<))

(defun curated (name type)
  (fixture-path (format nil "binary/~A.~A" name type)))

(defun reference-rows (wast-path)
  "Alist line -> reference octets (or :REFUSED) of tests/fixtures/reference/NAME.txt
for the spec fixture WAST-PATH; NIL when it has no modules."
  (let ((path (fixture-path (format nil "reference/~A.txt" (pathname-name wast-path)))))
    (when (probe-file path)
      (with-open-file (s path :external-format :utf-8)
        (loop for line = (read-line s nil)
              while line
              unless (or (zerop (length line)) (char= #\# (char line 0)))
                collect (let* ((space (position #\Space line))
                               (rest (subseq line (1+ space))))
                          (cons (parse-integer line :end space)
                                (if (and (>= (length rest) 7) (string= "refused" rest :end2 7))
                                    :refused
                                    (hex-octets rest)))))))))

(defun custom-named (module name)
  (find name (module-customs module) :key #'custom-name :test #'string=))

(defun binary-error (thunk)
  "The WASM-BINARY-ERROR THUNK signals, or NIL."
  (handler-case (progn (funcall thunk) nil)
    (wasm-binary-error (c) c)))

(defmacro binary-error-of (form)
  `(binary-error (lambda () ,form)))

(defun outcome (thunk)
  "T when THUNK returns true, NIL when false, the condition text when it signals."
  (handler-case (and (funcall thunk) t)
    (error (c) (princ-to-string c))))

(defun outcome-octets (thunk)
  "What THUNK returns, or the condition text when it signals."
  (handler-case (funcall thunk)
    (error (c) (princ-to-string c))))

(defun class-names (fields)
  (mapcar (lambda (field) (class-name (class-of field))) fields))

(defun signature (func-type)
  "(param-kinds result-kinds) of FUNC-TYPE, num types only."
  (list (mapcar (lambda (p) (num-type-kind (cdr p))) (func-type-params func-type))
        (mapcar #'num-type-kind (func-type-results func-type))))

(defun walk-instructions (function instructions)
  "Call FUNCTION on each of INSTRUCTIONS in preorder: body, then else arm."
  (dolist (insn instructions)
    (funcall function insn)
    (walk-instructions function (instruction-body insn))
    (walk-instructions function (instruction-else insn))))

(defun find-op (op instructions)
  "The first instruction of OP in INSTRUCTIONS, preorder."
  (walk-instructions (lambda (insn)
                       (when (eq op (instruction-op insn))
                         (return-from find-op insn)))
                     instructions)
  nil)

(defun comment-sites (module)
  "Sorted (text node slot) of every comment of MODULE. NODE is :MODULE, a field's
class name or an instruction's op; SLOT is :LEADING, :TRAILING or :ELSE-TRAILING."
  (let ((sites '()))
    (labels ((note (node where)
               (dolist (c (node-comments node))
                 (push (list (comment-text c) where :leading) sites))
               (dolist (c (node-trailing-comments node))
                 (push (list (comment-text c) where :trailing) sites)))
             (insns (list)
               (walk-instructions
                (lambda (insn)
                  (note insn (instruction-op insn))
                  (dolist (c (instruction-else-trailing-comments insn))
                    (push (list (comment-text c) (instruction-op insn) :else-trailing) sites)))
                list)))
      (note module :module)
      (dolist (field (module-fields module))
        (note field (class-name (class-of field)))
        (typecase field
          (func (insns (func-body field)))
          (global (insns (global-init field)))
          (element-segment (insns (elem-offset field)) (mapc #'insns (elem-items field)))
          (data-segment (insns (data-offset field)))))
      (sort sites (lambda (a b)
                    (string< (format nil "~S" a) (format nil "~S" b)))))))
