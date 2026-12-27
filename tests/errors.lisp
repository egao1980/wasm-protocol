(in-package #:wasm-protocol/tests)

(deftest condition-hierarchy
  (ok (subtypep 'wasm-error 'error))
  (ok (subtypep 'wat-syntax-error 'wasm-error))
  (ok (subtypep 'wat-unknown-identifier 'wat-syntax-error)))

(deftest error-line-and-column
  (let ((c (syntax-error-of (read-wat (format nil "(module~%  (func~%    i32.bogus))")))))
    (ok (typep c 'wat-syntax-error))
    (ok (eql 3 (and c (wat-syntax-error-line c))))
    (ok (eql 5 (and c (wat-syntax-error-column c))))
    (ok (stringp (and c (wat-syntax-error-message c))))
    (ok (search "3" (and c (princ-to-string c))) "report names the line"))
  (let ((c (syntax-error-of (read-wat "(module (func (i32.const 0x100000000) drop))"))))
    (ok (eql 1 (and c (wat-syntax-error-line c))))
    (ok (eql 26 (and c (wat-syntax-error-column c))))))

(deftest unknown-identifiers
  (let ((c (syntax-error-of (read-wat "(module (func call $nope))"))))
    (ok (typep c 'wat-unknown-identifier))
    (ok (equal "nope" (and c (wat-unknown-identifier-name c))))
    (ok (eq :func (and c (wat-unknown-identifier-space c))))
    (ok (eql 1 (and c (wat-syntax-error-line c))))
    (ok (eql 20 (and c (wat-syntax-error-column c)))))
  (loop for (text space) in
        '(("(module (func local.get $x drop))" :local)
          ("(module (func br $out))" :label)
          ("(module (func (type $t)))" :type)
          ("(module (func global.get $g drop))" :global)
          ("(module (func (drop (table.size $t))))" :table)
          ("(module (memory 1) (data (memory $m) (i32.const 0)))" :memory)
          ("(module (func elem.drop $e))" :elem)
          ("(module (func data.drop $d))" :data))
        do (let ((c (syntax-error-of (read-wat text))))
             (ok (and (typep c 'wat-unknown-identifier)
                      (eq space (wat-unknown-identifier-space c)))
                 text))))

(deftest duplicate-locals
  (loop for (text name) in
        '(("(func (param $a i32) (local $b i32) (local $b i32) (local $a i32))" "$a")
          ("(func (local $a i32) (local i32) (local $b i32) (local i32) (local $b i32))" "$b"))
        do (let ((c (syntax-error-of (read-wat (format nil "(module~%  ~A)" text)))))
             (ok (and c (search (format nil "duplicate local ~A" name) (princ-to-string c)))
                 "names the first one that comes again")
             (ok (eql 2 (and c (wat-syntax-error-line c)))))))

(deftest malformed-structure
  (loop for text in
        '("(module (func)" "(module (func)))" "(module (func $f) (func $f))"
          "(module (func (param $x i32) (local $x i32)))"
          "(module (type $t (func (param i32))) (func (type $t) (param i64)))"
          "(module (type $t (func)) (func (type $t) (result i32) unreachable))"
          "(module (func (block $a end $b)))" "(module (func block $a nop end $b))"
          "(module (func (i32.load align=3 (i32.const 0)) drop))"
          "(module (module))" "(module) (module)" "(module (func (local i33)))"
          "(module (func (i32.add (i32.const 1) i32.const 2)))" "(module (func nop))) "
          "(module (; unterminated" "(module (func current_memory drop))"
          "(module (memory 1) (import `m` `f` (func)))")
        do (ok (syntax-error-of (read-wat (w text))) text)))

(deftest skip-field-restart
  (let* ((seen nil)
         (mod (handler-bind ((wat-syntax-error
                               (lambda (c)
                                 (push (and (find-restart 'skip-field c) t) seen)
                                 (let ((r (find-restart 'skip-field c)))
                                   (when r (invoke-restart r))))))
                (read-wat "(module (func $a) (func i32.bogus) (func $b))"))))
    (ok (equal '(t) seen) "one error, with skip-field")
    (ok (equal '("a" "b") (mapcar #'func-name (module-funcs mod)))))
  (let ((restarts :not-signalled))
    (handler-case
        (handler-bind ((wat-syntax-error
                         (lambda (c)
                           (setf restarts (and (find-restart 'skip-field c) t)))))
          (read-wat "(module (func $a) (func (i32.const 1)"))
      (wat-syntax-error () nil))
    (ok (null restarts) "no skip-field when parentheses do not balance")))

(deftest use-value-restart
  (let* ((offered nil)
         (mod (handler-bind ((wat-unknown-identifier
                               (lambda (c)
                                 (let ((r (find-restart 'use-value c)))
                                   (setf offered (and r t))
                                   (when r (invoke-restart r 5))))))
                (read-wat "(module (func call $nope))")))
         (arg (first (instruction-args (first (func-body (first (module-funcs mod))))))))
    (ok offered)
    (ok (= 5 (idx-value arg)))
    (ok (null (idx-name arg)) "no entry at 5: the unknown name is dropped")))

(deftest use-value-output-reads-back
  (flet ((recover (text index)
           (handler-bind ((wat-unknown-identifier
                            (lambda (c) (use-value index c))))
             (read-wat text))))
    (testing "a func index takes that func's name"
      (let* ((mod (recover "(module
  (func $add (param i32 i32) (result i32) (i32.add (local.get 0) (local.get 1)))
  (func $main (result i32) (call $ad (i32.const 2) (i32.const 3))))" 0))
             (text (write-wat mod)))
        (ok (search "call $add" text))
        (ok (wasm-equal mod (read-wat text)))))
    (testing "a local index takes that local's name"
      (let* ((mod (recover "(module (func (param $x i32) (result i32) (local.get $y)))" 0))
             (text (write-wat mod)))
        (ok (search "local.get $x" text))
        (ok (wasm-equal mod (read-wat text)))))
    (testing "an unnamed entry prints the number"
      (let* ((mod (recover "(module (func) (func call $nope))" 0))
             (text (write-wat mod)))
        (ok (not (search "$nope" text)))
        (ok (wasm-equal mod (read-wat text)))))))
