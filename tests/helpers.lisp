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
