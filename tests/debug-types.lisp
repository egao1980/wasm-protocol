(in-package #:wasm-protocol/debug-tests)

;;; #18 module-type-space; #19 read-wat-input :func, type-instructions :locals.

(defun space-signatures (text)
  (let ((space (module-type-space (module-of text))))
    (and (typep space 'simple-vector)
         (every (lambda (type) (typep type 'func-type)) space)
         (map 'list #'signature space))))

(deftest debug-type-space-declared
  (ok (equal '((() ()) ((:i32) (:i32)))
             (space-signatures "(module (type (func)) (type (func (param i32) (result i32))))")))
  (ok (equalp #() (module-type-space (module-of "(module)"))) "an empty module")
  (ok (equal '(((:i32) ()))
             (space-signatures "(module (type $t (func (param i32))) (func (type $t)))"))
      "a use of a declared type adds none"))

(deftest debug-type-space-implicit
  (ok (equal '(((:i32) ()) ((:f32) ()) ((:i64) ()))
             (space-signatures "(module (type (func (param i32)))
                                  (import `m` `f` (func (param f32)))
                                  (func (param i64)) (func (param i32)) (func (param i64)))"))
      "declared first; implicit for an import and a func, once each, in field order")
  (ok (equal '((() (:i64)) ((:i32) ()) ((:f32) (:f32)))
             (space-signatures "(module (func $f (param i32)
                                          (block (param f32) (result f32) nop) drop
                                          (call_indirect (result i64) (i32.const 0)) drop)
                                        (table 1 funcref)
                                        (type (func (result i64))))"))
      "a later declared type still comes first and matches; the func's type before its body's")
  (ok (equal '((() ()) ((:i32) (:i64)))
             (space-signatures "(module (func (import `m` `g`)) (func (param i32) (result i64) (i64.const 0)))"))
      "a function import with no type use: [] -> []"))

(deftest debug-type-space-blocks
  (ok (equal '(((:i32) (:i32)) (() ()) (() (:i32 :i64)))
             (space-signatures
              "(module (type (func (param i32) (result i32)))
                 (func (block (result i32) (i32.const 1)) drop
                       (i32.const 1) (block (param i32) (result i32)) drop
                       (block (result i32 i64) (i32.const 1) (i64.const 2)) drop drop
                       (block (type 0) (i32.const 1)) drop))"))
      "one result or none: no type; params or several results: implicit unless declared")
  (ok (equal '((() ()) ((:i32) (:f64)) (() (:i32 :i32)))
             (space-signatures
              "(module (func (loop (param i32) (result f64) drop (f64.const 0)) drop)
                 (func (if (result i32 i32) (i32.const 1) (then (i32.const 1) (i32.const 2))
                                                    (else (i32.const 3) (i32.const 4))) drop drop))"))
      "loop and if too"))

(deftest debug-type-space-call-indirect
  (ok (equal '((() (:f64)) ((:i32) (:f64)))
             (space-signatures "(module (table 1 funcref)
                                  (func (result f64)
                                    (call_indirect (param i32) (result f64) (i32.const 1) (i32.const 0))))")))
  (ok (equal '((() ()) ((:i32) ()))
             (space-signatures "(module (type (func)) (table 1 funcref)
                                  (func (call_indirect (param i32) (i32.const 1) (i32.const 0))
                                        (call_indirect (type 0) (i32.const 0))
                                        (call_indirect (param i32) (i32.const 1) (i32.const 0))))"))
      "declared []->[] matches the func's type; one implicit for two equal uses"))

(deftest debug-type-space-unchanged-module
  (let* ((module (module-of "(module (func (param i64)) (func (block (param i32)) ))"))
         (fields (copy-list (module-fields module))))
    (module-type-space module)
    (ok (equal fields (module-fields module)) "no field added")
    (ok (null (module-types module)) "no type definition added")))

(defun binary-fixture-texts ()
  "The curated binary fixtures tests/fixtures/binary/*.wat, sorted."
  (sort (mapcar #'namestring
                (directory (merge-pathnames (make-pathname :name :wild :type "wat")
                                            (asdf:system-relative-pathname
                                             "wasm-protocol" "tests/fixtures/binary/"))))
        #'string<))

(defun file-text (pathname)
  (with-open-file (in pathname :external-format :utf-8)
    (let ((text (make-string (file-length in))))
      (subseq text 0 (read-sequence text in)))))

(deftest debug-type-space-is-the-writers
  (let ((files (binary-fixture-texts)))
    (ok (< 5 (length files)) "the curated binary fixtures")
    (dolist (file files)
      (let* ((module (read-wat (file-text file)))
             (written (read-wasm (write-wasm module))))
        (ok (equalp (map 'list #'signature (module-type-space module))
                    (mapcar (lambda (def) (signature (type-def-type def))) (module-types written)))
            (format nil "~A: the type section write-wasm writes" (pathname-name file)))))))

(defun local-index (instructions)
  "The index of the first instruction's first argument."
  (idx-value (first (instruction-args (first instructions)))))

(deftest debug-read-wat-input-func
  (let* ((module (module-of *locals-module*))
         (func (first (module-funcs module))))
    (multiple-value-bind (insns kind) (read-wat-input "(local.get $n)" :module module :func func)
      (ok (eq :instructions kind))
      (ok (eql 1 (local-index insns)) "a param by name"))
    (ok (eql 2 (local-index (read-wat-input "(local.get $tmp)" :module module :func func)))
        "a local by name, after the params")
    (ok (equal '(1 0)
               (mapcar (lambda (insn) (idx-value (first (instruction-args insn))))
                       (read-wat-input "(local.set $sum (local.get $n))" :module module :func func)))
        "folded: local.get $n, then local.set $sum")
    (ok (eql 1 (idx-value (first (instruction-args (second (read-wat-input "(local.tee $n (i32.const 1))"
                                                                           :module module :func func)))))))
    (ok (eql 3 (local-index (read-wat-input "(local.get 3)" :module module :func func)))
        "numeric indices as before")
    (ok (eql 0 (local-index (read-wat-input "(local.get $sum)" :func func)))
        "FUNC alone, without MODULE")
    (ok (typep (caught (read-wat-input "(local.get $nope)" :module module :func func))
               'wat-unknown-identifier))
    (ok (typep (caught (read-wat-input "(local.get $n)" :module module))
               'wat-unknown-identifier)
        "without FUNC, as before")
    (let* ((typed (module-of "(module (type $t (func (param i32 i64)))
                                 (func $g (type $t) (local $x f64) nop))"))
           (g (first (module-funcs typed))))
      (ok (eql 2 (local-index (read-wat-input "(local.get $x)" :module typed :func g)))
          "a type use by index: unnamed params still count"))))

(deftest debug-type-instructions-locals
  (ok (equalp (list (list :i32) nil nil)
              (multiple-value-bind (results params polymorphic)
                  (type-instructions (read-wat-input "(local.get 0)") :locals (list (vt :i32)))
                (list (mapcar #'type-key results) params polymorphic))))
  (ok (equal '(:f64)
             (mapcar #'type-key
                     (type-instructions (read-wat-input "(local.get 1)")
                                        :locals (list (vt :i32) (vt :f64))))))
  (ok (equal '((:i32) (:i32))
             (multiple-value-bind (results params)
                 (type-instructions (read-wat-input "local.tee 0") :locals (list (vt :i32)))
               (list (mapcar #'type-key results) (mapcar #'type-key params))))
      "local.tee takes its operand as a param")
  (ok (null (type-instructions (read-wat-input "(local.set 0 (i32.const 1))")
                               :locals (list (vt :i32)))))
  (ok (validation-error-p (caught (type-instructions (read-wat-input "(local.set 0 (i64.const 1))")
                                                     :locals (list (vt :i32))))
                          "type mismatch"))
  (ok (validation-error-p (caught (type-instructions (read-wat-input "(local.get 2)")
                                                     :locals (list (vt :i32) (vt :i32))))
                          "unknown local 2"))
  (ok (validation-error-p (caught (type-instructions (read-wat-input "(local.get 0)")))
                          "unknown local 0")
      "no locals by default, as before")
  (let ((module (module-of "(module (global $g (mut i64) (i64.const 0)))")))
    (ok (equal '(:i64)
               (mapcar #'type-key
                       (type-instructions (read-wat-input "(global.set $g (local.get 0)) (global.get $g)"
                                                          :module module)
                                          :module module :locals (list (vt :i64)))))
        "locals with a module")))
