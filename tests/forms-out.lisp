(in-package #:wasm-protocol/tests)

;;; Slice 9 (wasm-protocol#56): forms out (WAT-FORMS), printing and reading
;;; them back through the Lisp printer and reader.

(defun scratch-package ()
  (make-package (symbol-name (gensym "WAT-FORMS-")) :use '()))

(defmacro with-scratch-package ((var) &body body)
  `(let ((,var (scratch-package)))
     (unwind-protect (progn ,@body)
       (delete-package ,var))))

(defun keywordized (form)
  "FORM with every symbol replaced by the keyword of the same name."
  (cond ((and (symbolp form) form) (intern (symbol-name form) :keyword))
        ((consp form) (cons (keywordized (car form)) (keywordized (cdr form))))
        (t form)))

(defun forms-of (text &rest keys)
  "WAT-FORMS of the module TEXT (backquotes as double quotes), KEYS passed on,
symbols as keywords."
  (with-scratch-package (p)
    (keywordized (apply #'wat-forms (m text) :package p keys))))

(defun printed-and-read (forms package)
  "FORMS printed with PRIN1 under standard syntax in PACKAGE, read back in a
fresh package."
  (let ((text (with-standard-io-syntax
                (let ((*package* package)) (prin1-to-string forms)))))
    (with-scratch-package (other)
      (with-standard-io-syntax
        (let ((*package* other) (*read-eval* nil))
          (read-from-string text))))))

(defun float-arg (text)
  "The constant of the one instruction of the one function of TEXT, in forms out."
  (with-scratch-package (p)
    (let* ((forms (wat-forms (m text) :package p))
           (func (find "FUNC" (rest (first forms)) :key (lambda (x) (and (consp x) (symbol-name (first x))))
                                                    :test #'equal))
           (insn (car (last func))))
      (second insn))))

(defun token-name (symbol)
  (and (symbolp symbol) (string-downcase (symbol-name symbol))))

(deftest forms-out-module
  (with-scratch-package (p)
    (let ((forms (wat-forms (m "(module (func $f (result i32) (i32.const 7)))") :package p)))
      (ok (equal '((:module (:func :$f (:result :i32) (:i32.const 7)))) (keywordized forms)))
      (ok (eq p (symbol-package (first (first forms)))) "symbols are interned in PACKAGE")
      (ok (equal "MODULE" (symbol-name (first (first forms)))) "under the up-cased text")))
  (ok (equal '((:module (:func :$f (:result :i32) :i32.const 7)))
             (forms-of "(module (func $f (result i32) (i32.const 7)))" :style :flat))
      ":flat")
  (ok (equal '((:module (:memory 1)
                (:func (:result :i32) (:i32.load :offset=4 :align=2 (:i32.const 0)))))
             (forms-of "(module (memory 1) (func (result i32) (i32.load offset=4 align=2 (i32.const 0))))"))))

(deftest forms-out-ids
  (ok (equal '((:module (:func (:id "Add") (:result :i32) (:i32.const 1))
                (:func :$b (:result :i32) (:call (:id "Add")))))
             (forms-of "(module (func $Add (result i32) (i32.const 1)) (func $b (result i32) (call $Add)))")))
  (ok (equal '((:module (:func (:id "ABC"))))
             (forms-of "(module (func $ABC))"))))

(deftest forms-out-numbers
  (ok (eql 1.5f0 (float-arg "(module (func (result f32) (f32.const 1.5)))")) "f32: a single-float")
  (ok (eql 1.5d0 (float-arg "(module (func (result f64) (f64.const 1.5)))")) "f64: a double-float")
  (ok (eql 0.1f0 (float-arg "(module (func (result f32) (f32.const 0.1)))")))
  (ok (eql 0.1d0 (float-arg "(module (func (result f64) (f64.const 0.1)))")))
  (let ((z (float-arg "(module (func (result f32) (f32.const -0.0)))")))
    (ok (and (typep z 'single-float) (zerop z) (minusp (float-sign z))) "-0.0 keeps its sign"))
  (ok (equal "inf" (token-name (float-arg "(module (func (result f32) (f32.const inf)))"))))
  (ok (equal "-inf" (token-name (float-arg "(module (func (result f64) (f64.const -inf)))"))))
  (ok (equal "nan:0x200000" (token-name (float-arg "(module (func (result f32) (f32.const nan:0x200000)))"))))
  (ok (equal "-nan:0x1" (token-name (float-arg "(module (func (result f64) (f64.const -nan:0x1)))"))))
  (ok (eql -1 (float-arg "(module (func (result i32) (i32.const 0xffffffff)))")) "integers")
  (let ((v (with-scratch-package (p)
             (keywordized (wat-forms (read-wat-input "(v128.const i32x4 1 2 3 4)") :package p)))))
    (ok (equal "I32X4" (symbol-name (second (first v)))))
    (ok (every #'integerp (cddr (first v))) "v128 lanes are integers")))

(deftest forms-out-strings
  (flet ((data-string (text)
           (car (last (find :data (rest (first (forms-of text)))
                            :key (lambda (x) (and (consp x) (first x))))))))
    (ok (equal "hi" (data-string "(module (memory 1) (data (i32.const 0) `hi`))")))
    (ok (equal (format nil "a~%b") (data-string "(module (memory 1) (data (i32.const 0) `a\\0ab`))"))
        "newline and tab stay in a string")
    (let ((v (data-string "(module (memory 1) (data (i32.const 0) `\\00\\01\\ff`))")))
      (ok (typep v 'simple-vector) "not UTF-8: a simple-vector")
      (ok (equalp #(0 1 255) v)))
    (ok (typep (data-string "(module (memory 1) (data (i32.const 0) `a\\0db`))") 'simple-vector)
        "a carriage return: octets")
    (ok (equal (string (code-char #x3bb))
               (data-string "(module (memory 1) (data (i32.const 0) `\\u{3bb}`))")))))

(deftest forms-out-comments
  (ok (equal '((:comment " head")
               (:module (:comment "@think 3") (:func :$f) (:block-comment " b ") (:func :$g)
                (:comment " tail")))
             (forms-of (lines ";; head" "(module" ";;@think 3" "(func $f)" "(; b ;)" "(func $g)"
                              ";; tail" ")")))))

(deftest forms-out-objects
  (let* ((mod (m "(module (func $f (param i32) (result i32) (i32.add (local.get 0) (i32.const 1))))"))
         (func (first (module-funcs mod))))
    (with-scratch-package (p)
      (let ((one (wat-forms func :package p)))
        (ok (= 1 (length one)) "a field is one item")
        (ok (eq :fields (nth-value 1 (read-wat-forms one))))
        (ok (wasm-equal (list func) (read-wat-forms one))))
      (let ((items (wat-forms (func-body func) :package p :style :flat)))
        (ok (equal '(:local.get 0 :i32.const 1 :i32.add) (keywordized items))
            "flat instructions are their items")
        (ok (wasm-equal (func-body func) (read-wat-forms items))))
      (ok (wasm-equal mod (read-wat-forms (wat-forms mod :package p)))))
    (ok (signals (wat-forms mod :package (find-package :keyword))) "not the keyword package")))

(deftest forms-out-print-and-read
  (let ((mod (m (lines ";; head" "(module $M"
                       "(memory 1)"
                       "(func $Add (export `add`) (param $x f32) (result f32) ;;@think"
                       "(f32.add (local.get $x) (f32.const nan:0x200000)))"
                       "(func $g (result f64) (f64.const -0.0))"
                       "(data (i32.const 0) `\\00\\ff text \\` \\\\`)"
                       "(; b ;))"))))
    (with-scratch-package (p)
      (dolist (style '(:folded :flat))
        (let* ((forms (wat-forms mod :package p :style style))
               (back (printed-and-read forms p)))
          (ok (wasm-equal mod (read-wat-forms back)) (format nil "~(~A~)" style)))))))

(deftest forms-3.0-ids-and-annotations
  (ok (same-input-p '((module (func $f (@name "x") (result i32) (@foo bar) (i32.const 1))))
                    "(module (func $f (@name `x`) (result i32) (@foo bar) (i32.const 1)))")
      "annotations are dropped, as in text")
  (ok (same-input-p `((func (:id ,(format nil "a b~Cc" #\Tab))) (func (call (:id ,(format nil "a b~Cc" #\Tab)))))
                    "(func $`a b\\09c`) (func (call $`a b\\09c`))")
      "(:id ...) for a quoted id")
  (let ((name (coerce (list (code-char #xf61a) (code-char #xf4a9)) 'string)))
    (with-scratch-package (p)
      (let ((forms (wat-forms (read-wat-input (format nil "(func $\"~A\")" name)) :package p)))
        (ok (equal `((:func (:id ,name))) (keywordized forms))
            "a non-ASCII id comes out as (:id ...)")
        (ok (equal name (func-name (first (read-wat-forms forms)))))))))
