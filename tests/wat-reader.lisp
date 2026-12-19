(in-package #:wasm-protocol/tests)

;;; Slice 9 (wasm-protocol#56): the opt-in reader macro #w.

(defun read-w (string &rest keys)
  "The first Lisp object of STRING (backquotes as double quotes), read with
(apply #'wat-readtable KEYS) in this package."
  (let ((*readtable* (apply #'wat-readtable keys))
        (*package* (find-package '#:wasm-protocol/tests)))
    (read-from-string (w string))))

(defun same-as-text-p (text &rest keys)
  "#w on TEXT (backquotes as double quotes) read with READ-WAT-FORMS gives what
READ-WAT-INPUT gives for TEXT: kind and object."
  (multiple-value-bind (a ka) (apply #'read-wat-forms (list (read-w (concatenate 'string "#w" text)))
                                     keys)
    (multiple-value-bind (b kb) (apply #'read-wat-input (w text) keys)
      (and (eq ka kb) (wasm-equal a b)))))

(defun reader-error-of (string)
  (handler-case (progn (read-w string) nil)
    (wat-reader-error (c) c)))

(deftest wat-readtable-is-opt-in
  (let ((before (get-dispatch-macro-character #\# #\w))
        (table (wat-readtable)))
    (ok (readtablep table))
    (ok (not (eq table *readtable*)) "a new readtable")
    (ok (eql before (get-dispatch-macro-character #\# #\w)) "*readtable* is not changed")
    (ok (get-dispatch-macro-character #\# #\w table))
    (ok (get-dispatch-macro-character #\# #\W table) "#W too"))
  (ok (readtablep (wat-readtable :readtable nil)) "NIL: from the standard readtable")
  (ok (equal '(func $a) (read-w "#!(func $a)" :sub-char #\!)) "another dispatch character"))

(deftest wat-reader-forms
  (ok (equal '(func $a (result i32) (i32.const 42)) (read-w "#w(func $a (result i32) (i32.const 42))")))
  (ok (equal '(func $a) (read-w "#w  (func $a)")) "blanks before the group")
  (let ((form (read-w "#w(i32.const 0x2a)")))
    (ok (symbolp (second form)) "a number that is not plain decimal stays a symbol")
    (ok (equal "0x2a" (string-downcase (symbol-name (second form))))))
  (ok (equal '(func (:id "Add")) (read-w "#w(func $Add)")) "an upper-case id")
  (ok (equal "x" (second (read-w "#w(export `x` (func 0))"))) "strings")
  (ok (equal '(func (:comment " kept") (:block-comment " too "))
             (read-w (format nil "#w(func ;; kept~%(; too ;))")))
      "comments are directives")
  (ok (equal '(1 2) (let ((*readtable* (wat-readtable)))
                      (with-input-from-string (s "#w(func $a) 1 #w(func $b) 2")
                        (list (progn (read s) (read s)) (progn (read s) (read s))))))
      "the stream goes on after the group"))

(deftest wat-reader-reads-like-text
  (ok (same-as-text-p (lines "(func $Add (param $X i32) (result i32) ;; a comment"
                             "  (local.get $X))")))
  (ok (same-as-text-p "(module (func (result f32) (f32.const 1.00000005960464477539062499)))")
      "decimal digits beyond a float, rounded once")
  (ok (same-as-text-p "(module (func (result f32) (f32.const 0x1.8p+1)))"))
  (ok (same-as-text-p "(module (func (result f64) (f64.const -nan:0x1)))"))
  (ok (same-as-text-p "(module (func (result f32) (f32.const -0)))") "-0 is not 0")
  (ok (same-as-text-p "(module (func (result i32) (i32.const 1_000)))"))
  (ok (same-as-text-p "(module (memory 1) (data (i32.const 0) `a\\`b\\00\\u{3bb}` `\\ff`))"))
  (ok (same-as-text-p (lines "(module" "  (; one (; nested ;) ;)" "  (func $f (export `f`))" "  ;;@think 2" ")")))
  (ok (same-as-text-p "(call $h)" :module (m "(module (func $f) (func $h))"))
      "instructions with :module")
  (ok (syntax-error-of (read-wat-forms (list (read-w "#w(memory +1)"))))
      "+1 is no u32, through #w as in text")
  (ok (syntax-error-of (read-wat-forms (list (read-w "#w(func (i32.const 0X10))"))))
      "0X10 is malformed, through #w as in text"))

(deftest wat-reader-errors
  (let ((c (reader-error-of "#w(func")))
    (ok c "end of file")
    (ok (typep c 'reader-error))
    (ok (typep c 'wat-syntax-error)))
  (ok (reader-error-of "#w(func `abc)") "unterminated string")
  (ok (reader-error-of "#w(func (; x)") "unterminated block comment")
  (ok (reader-error-of "#w func") "no group")
  (let ((c (reader-error-of (format nil "#w(func~%  `abc)"))))
    (ok (and c (eql 2 (wat-syntax-error-line c)) (eql 3 (wat-syntax-error-column c)))
        "line and column count from the ( after #w"))
  (ok (eql 7 (read-w "#+(or) #w(func `a ) b` (; ) ;)) 7")) "*read-suppress*: skipped"))

(deftest wat-reader-in-a-file
  (let* ((source (fixture-path "forms/reader-file.wat-lisp"))
         (fasl (merge-pathnames (make-pathname :name (symbol-name (gensym "WAT-READER-FILE-"))
                                               :type "fasl")
                                (uiop:temporary-directory)))
         (before (get-dispatch-macro-character #\# #\w)))
    (unwind-protect
         (progn
           (ok (compile-file source :output-file fasl :verbose nil :print nil))
           (ok (eql before (get-dispatch-macro-character #\# #\w))
               "compile-file put *readtable* back")
           (ok (load fasl))
           (ok (equal '(func (:id "Add") (result i32) (:comment " kept") (i32.const 42))
                      (symbol-value (find-symbol "*READER-FILE-FORM*" '#:wasm-protocol/tests))))
           (ok (wasm-equal (m "(module (func $Add (export `add`) (result i32) (i32.const 0x2a)))")
                           (symbol-value (find-symbol "*READER-FILE-MODULE*" '#:wasm-protocol/tests)))
               "#w inside the wat macro"))
      (when (probe-file fasl) (delete-file fasl)))))
