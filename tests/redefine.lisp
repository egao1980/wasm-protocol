(in-package #:wasm-protocol/tests)

;;; read-wat-input :redefine (wasm-protocol#12)

(defparameter *redefine-wat*
  "(module
  (global $g (mut i32) (i32.const 0))
  (func $add (param i32 i32) (result i32) (i32.add (local.get 0) (local.get 1)))
  (func $twice (param i32) (result i32) (call $add (local.get 0) (local.get 0)))
  (func $h (result i32) (i32.const 7)))")

(defun read-input (string &rest keys)
  "All values of READ-WAT-INPUT on STRING (backquotes as double quotes), as a list."
  (multiple-value-list (apply #'read-wat-input (w string) keys)))

(defun module-func (module name)
  (find name (module-funcs module) :key #'func-name :test #'equal))

(deftest redefine-off-by-default
  (let* ((mod (m *redefine-wat*))
         (c (syntax-error-of (read-wat-input "(func $add (param i32 i32) (result i32) (i32.const 0))"
                                             :module mod))))
    (ok (typep c 'wat-syntax-error) "a redefinition is refused without :redefine")
    (ok (not (typep c 'wat-unknown-identifier)))
    (ok (and c (search "duplicate func $add" (princ-to-string c))) (princ-to-string c))))

(deftest redefine-returns-replaces
  (let ((mod (m *redefine-wat*)))
    (destructuring-bind (fields kind &optional replaces)
        (read-input "(func $add (param i32 i32) (result i32) (i32.sub (local.get 0) (local.get 1)))"
                    :module mod :redefine t)
      (ok (eq :fields kind))
      (ok (= 1 (length fields)))
      (ok (= 1 (length replaces)) "one (new . old) pair")
      (ok (eq (first fields) (car (first replaces))) "NEW is the field read")
      (ok (eq (module-func mod "add") (cdr (first replaces))) "OLD is the module's field")
      (ok (= 4 (length (module-fields mod))) "the module is not modified"))))

(deftest redefine-takes-the-old-index
  (let ((mod (m *redefine-wat*)))
    (destructuring-bind (fields kind &optional replaces)
        (read-input "(func $add (param i32 i32) (result i32)
                       (if (result i32) (local.get 0)
                         (then (call $add (i32.const 0) (call $h)))
                         (else (local.get 1))))
                     (func $k (result i32) (call $add (i32.const 1) (call $twice (i32.const 2))))"
                    :module mod :redefine t)
      (declare (ignore kind))
      (ok (= 1 (length replaces)) "only $add is a redefinition")
      (let* ((if-insn (find :if (func-body (first fields)) :key #'instruction-op))
             (then-calls (and if-insn
                              (remove :call (instruction-body if-insn)
                                      :key #'instruction-op :test-not #'eq)))
             (k-calls (remove :call (func-body (second fields))
                              :key #'instruction-op :test-not #'eq)))
        (ok (equal '(2 0) (mapcar (lambda (insn) (idx-value (arg1 insn))) then-calls))
            "in the new $add: $h is 2, the call to itself takes the replaced index 0")
        (ok (equal '(1 0) (mapcar (lambda (insn) (idx-value (arg1 insn))) k-calls))
            "in $k: $twice 1, $add 0")))
    (destructuring-bind (fields &rest more)
        (read-input "(func $k (result i32) (call $h)) (func $add (param i32 i32) (result i32) (call $k))"
                    :module mod :redefine t)
      (declare (ignore more))
      (ok (= 2 (idx-value (arg1 (first (func-body (first fields))))))
          "$h keeps its index")
      (ok (= 3 (idx-value (arg1 (first (func-body (second fields))))))
          "a new func is appended after the module's funcs: the redefinition adds none"))))

(deftest redefine-feeds-validate-fields
  (let ((mod (m *redefine-wat*)))
    (destructuring-bind (fields kind replaces)
        (read-input "(func $add (param i32 i32) (result i32) (i32.sub (local.get 0) (call $h)))"
                    :module mod :redefine t)
      (declare (ignore kind))
      (ok (eq fields (validate-fields fields mod :replaces replaces)) "same type: valid"))
    (destructuring-bind (fields kind replaces)
        (read-input "(func $add (param i64 i64) (result i64) (i64.add (local.get 0) (local.get 1)))"
                    :module mod :redefine t)
      (declare (ignore kind))
      (let ((c (validation-error-of (validate-fields fields mod :replaces replaces))))
        (ok c "a changed type: the caller no longer validates")
        (ok (and c (eq (module-func mod "twice") (wasm-validation-error-field c))) "names $twice")))))

(deftest redefine-other-spaces
  (let ((mod (m *redefine-wat*)))
    (destructuring-bind (fields kind replaces)
        (read-input "(global $g (mut i32) (i32.const 5)) (func $k (result i32) (global.get $g))"
                    :module mod :redefine t)
      (declare (ignore kind))
      (ok (= 1 (length replaces)))
      (ok (eq (first fields) (car (first replaces))))
      (ok (eq (first (module-globals mod)) (cdr (first replaces))))
      (ok (= 0 (idx-value (arg1 (first (func-body (second fields))))))))))

(defun redefinition-error (module-text redefinition)
  "The WASM-VALIDATION-ERROR of VALIDATE-FIELDS for REDEFINITION in MODULE-TEXT, or
NIL; checked against VALIDATE-MODULE on the merged fields."
  (let ((mod (m module-text)))
    (destructuring-bind (fields kind replaces) (read-input redefinition :module mod :redefine t)
      (declare (ignore kind))
      (let* ((merged (make-instance 'wasm-module
                                    :fields (wasm-protocol::merge-fields (module-fields mod) fields replaces)))
             (whole (validation-error-of (validate-module merged)))
             (part (validation-error-of (validate-fields fields mod :replaces replaces))))
        (ok (eq (null whole) (null part)) "validate-module agrees")
        part))))

(deftest-parametrize redefine-type-rechecks-its-users
    ((module redefinition field) :ids ("value types" "cast" "supertype" "local" "global" "through another type"
                                       "through a callee" "through a callee's type use" "rec group")
     ;; #71: users that name the type in value types or type definitions only
     ("(module (type $u (sub (struct (field i32)))) (type $t (sub $u (struct (field i32)))) (func $g (param (ref null $t)) (result (ref null $u)) (local.get 0)))"
      "(type $t (sub (struct (field i64))))" 'func)
     ("(module (type $u (sub (struct (field i32)))) (type $t (sub $u (struct (field i32)))) (func $g (param anyref) (result (ref $u)) (ref.cast (ref $t) (local.get 0))))"
      "(type $t (sub (struct (field i64))))" 'func)
     ("(module (type $u (sub (struct (field i32)))) (type $t (sub $u (struct (field i32)))))"
      "(type $u (sub (struct (field i64))))" 'type-def)
     ("(module (type $t (struct)) (func $g (result structref) (local $x (ref null $t)) (local.get $x)))"
      "(type $t (array i8))" 'func)
     ("(module (type $t (struct)) (import \"m\" \"n\" (global $n (ref null $t))) (global $m structref (global.get $n)))"
      "(type $t (array i8))" 'global)
     ("(module (type $u (struct)) (type $t (struct (field (ref null $u)))) (func $g (param (ref $t)) (result structref) (struct.get $t 0 (local.get 0))))"
      "(type $u (array i8))" 'func)
     ("(module (type $u (struct)) (func $h (result (ref null $u)) (unreachable)) (func $g (result structref) (call $h)))"
      "(type $u (array i8))" 'func)
     ("(module (type $f (func (result i32))) (func $h (type $f) (unreachable)) (func $g (result i32) (call $h)))"
      "(type $f (func (result i64)))" 'func)
     ("(module (type $u (struct)) (rec (type $a (struct (field (ref null $u)))) (type $b (struct (field (ref null $a))))) (func $g (param (ref $b)) (result structref) (struct.get $a 0 (ref.as_non_null (struct.get $b 0 (local.get 0))))))"
      "(type $u (array i8))" 'func))
  (let ((c (redefinition-error module redefinition)))
    (ok c "refused")
    (ok (and c (typep (wasm-validation-error-field c) field)) "names the user")))

(deftest redefine-type-keeps-valid-users
  (ok (null (redefinition-error "(module (type $t (struct (field i32))) (type $n (struct (field (ref null $t)))) (func $g (param (ref null $t)) (result (ref null $t)) (local.get 0)))"
                                "(type $t (struct (field i64)))"))
      "a change its users can take is accepted"))

(deftest redefine-limits
  (let ((mod (m "(module (import `m` `f` (func $f)) (func $g))")))
    (ok (typep (syntax-error-of (read-wat-input "(func $f)" :module mod :redefine t))
               'wat-syntax-error)
        "an import is not redefined by a func: different classes, still a duplicate")
    (ok (typep (syntax-error-of (read-wat-input "(func $g) (func $g)" :module mod :redefine t))
               'wat-syntax-error)
        "a name defined twice in the input itself is still a duplicate")))

(deftest redefine-reads-imports
  (let ((mod (m "(module (func $f))"))
        (import "(import `env` `g` (func $g))"))
    (ok (syntax-error-of (read-input import :module mod)) "without :redefine: a syntax error")
    (destructuring-bind (fields kind replaces) (read-input import :module mod :redefine t)
      (ok (and (eq :fields kind) (null replaces) (typep (first fields) 'wasm-import)))
      (let ((c (validation-error-of (validate-fields fields mod :replaces replaces))))
        (ok (and c (search "import after function" (wasm-validation-error-message c)))
            "the validator refuses it: it would renumber $f")))
    (let ((fields (first (read-input "(global $k (import `env` `k`) i32)" :module mod :redefine t))))
      (ok (eq fields (validate-fields fields mod)) "an import that renumbers nothing is accepted"))
    (ok (syntax-error-of (read-input "(func $h) (import `env` `g` (func))" :module mod :redefine t))
        "after a definition of the input itself: still a syntax error")))

(deftest redefine-third-value
  (let ((mod (m *redefine-wat*)))
    (ok (null (third (read-input "(func $new)" :module mod :redefine t)))
        "no redefinition: NIL")
    (ok (null (third (read-input "(func $new)" :module mod))) "without :redefine: NIL")
    (ok (null (third (read-input "(call $h)" :module mod :redefine t))) "instructions: NIL")
    (ok (null (third (read-input "(module (func $add))" :module mod :redefine t))) "a module: NIL")
    (ok (null (third (read-input "(func $add)" :redefine t))) "no module: nothing to redefine")))
