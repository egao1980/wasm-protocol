(in-package #:wasm-protocol/tests)

(deftest validation-errors-name-the-line
  (flet ((report (text)
           (handler-case (progn (validate-module (read-wat text)) nil)
             (wasm-validation-error (c) (princ-to-string c)))))
    (ok (contains "(line 2, column 3)" (report (format nil "(module (func~%  (drop (nop))))"))) "the instruction")
    (ok (contains "(line 2, column 1)" (report (format nil "(module~%(func (result i32)))"))) "else the field")))

;;; Slice 3: validation and the typing of a bare instruction sequence (wasm-protocol#3).

(defun validation-error-p (condition)
  "True when CONDITION is a WASM-VALIDATION-ERROR (false while that class is undefined)."
  (let ((class (find-class 'wasm-validation-error nil)))
    (and class (typep condition class) t)))

(defun validation-error (thunk)
  "The WASM-VALIDATION-ERROR THUNK signals, or NIL (no error, or another error)."
  (handler-case (progn (funcall thunk) nil)
    (error (c) (and (validation-error-p c) c))))

(defmacro validation-error-of (form)
  `(validation-error (lambda () ,form)))

(defun vts= (types designators)
  "TYPES (a list of val-types) is the types DESIGNATORS name, in order."
  (and (listp types)
       (= (length types) (length designators))
       (every #'vt= types designators)))

(defun starts-with (prefix string)
  (and (stringp string)
       (<= (length prefix) (length string))
       (string= prefix string :end2 (length prefix))))

(defun instrs (string &optional module)
  "The instructions STRING (backquotes as double quotes) reads as against MODULE."
  (multiple-value-bind (object kind) (read-wat-input (w string) :module module)
    (assert (eq kind :instructions))
    object))

(defun new-fields (string &optional module)
  "The fields STRING (backquotes as double quotes) reads as, appended to MODULE."
  (multiple-value-bind (object kind) (read-wat-input (w string) :module module)
    (assert (eq kind :fields))
    object))

(defun typed (string &rest keys &key module &allow-other-keys)
  "The values of TYPE-INSTRUCTIONS on STRING read against MODULE, as a list."
  (multiple-value-list (apply #'type-instructions (instrs string module) keys)))

(defmacro with-typing ((results params polymorphic) (string &rest keys) &body body)
  `(destructuring-bind (&optional ,results ,params ,polymorphic &rest more)
       (typed ,string ,@keys)
     (declare (ignorable ,results ,params ,polymorphic more))
     ,@body))

(defun error-op (condition)
  (let ((instruction (wasm-validation-error-instruction condition)))
    (and instruction (instruction-op instruction))))

(defun error-message-starts (prefix condition)
  (and condition (starts-with prefix (wasm-validation-error-message condition))))

(defun mentions-all (condition &rest needles)
  "Every one of NEEDLES is in CONDITION's report."
  (let ((text (princ-to-string condition)))
    (every (lambda (needle) (contains needle text)) needles)))

(defparameter *context-wat*
  "(module
  (func $add (param i32 i32) (result i32) (i32.add (local.get 0) (local.get 1)))
  (global $g i64 (i64.const 7))
  (global $c (mut i32) (i32.const 0))
  (memory 1)
  (export `add` (func $add)))")

(defun context-module () (m *context-wat*))

;;; type-instructions

(deftest type-instructions-constant-expression
  (with-typing (results params polymorphic) ("(i32.add (i32.const 1) (i32.const 2))")
    (ok (vts= results '(:i32)) "results (i32)")
    (ok (null params) "no params")
    (ok (null polymorphic) "reachable end")))

(deftest type-instructions-empty
  (ok (equal '(nil nil nil) (multiple-value-list (type-instructions '())))))

(deftest type-instructions-needs-params
  (with-typing (results params polymorphic) ("i32.add")
    (ok (vts= results '(:i32)))
    (ok (vts= params '(:i32 :i32)) "flat i32.add takes two i32")
    (ok (null polymorphic)))
  (with-typing (results params polymorphic) ("i64.eqz i32.add")
    (ok (vts= results '(:i32)))
    (ok (vts= params '(:i32 :i64)) "params deepest first"))
  (with-typing (results params polymorphic) ("(i32.const 1) (i32.const 0) select")
    (ok (vts= results '(:i32)))
    (ok (vts= params '(:i32)) "select's missing operand has the other one's type")))

(deftest type-instructions-module-context
  (let ((ctx (context-module)))
    (with-typing (results params polymorphic) ("(call $add (i32.const 1) (i32.const 2))" :module ctx)
      (ok (vts= results '(:i32)) "call result")
      (ok (null params))
      (ok (null polymorphic)))
    (with-typing (results params polymorphic) ("(call $add (i32.const 1))" :module ctx)
      (ok (vts= results '(:i32)))
      (ok (vts= params '(:i32)) "the call's first argument is a param"))
    (with-typing (results params polymorphic) ("(global.get $g)" :module ctx)
      (ok (vts= results '(:i64)) "global type")
      (ok (null params)))
    (with-typing (results params polymorphic) ("(global.set $c (i32.const 5))" :module ctx)
      (ok (null results))
      (ok (null params)))
    (with-typing (results params polymorphic) ("(i32.load (i32.const 0))" :module ctx)
      (ok (vts= results '(:i32)) "memory of the module"))
    (with-typing (results params polymorphic) ("(call $add (i32.const 1)) (global.get $g)" :module ctx)
      (ok (vts= results '(:i32 :i64)) "results bottom first")
      (ok (vts= params '(:i32))))))

(deftest type-instructions-unknown-index
  (let* ((ctx (context-module))
         (c (validation-error-of (type-instructions (instrs "(call 7)" ctx) :module ctx))))
    (ok (error-message-starts "unknown function 7" c))
    (ok (and c (eq :call (error-op c)))))
  (ok (error-message-starts "unknown local 0"
                            (validation-error-of (type-instructions (instrs "(local.get 0)"))))
      "a bare sequence has no locals")
  (ok (error-message-starts "unknown memory 0"
                            (validation-error-of
                             (type-instructions (instrs "(i32.load (i32.const 0))"))))
      "no module, no memory"))

(deftest type-instructions-polymorphic
  (with-typing (results params polymorphic) ("unreachable")
    (ok (null results))
    (ok (null params))
    (ok polymorphic "polymorphic end"))
  (with-typing (results params polymorphic) ("unreachable i32.add")
    (ok (vts= results '(:i32)) "the known top")
    (ok (null params) "nothing taken after unreachable")
    (ok polymorphic))
  (with-typing (results params polymorphic) ("(i32.const 1) unreachable")
    (ok (null results) "unreachable drops the frame")
    (ok polymorphic))
  (with-typing (results params polymorphic) ("unreachable drop")
    (ok (null results))
    (ok (null params))
    (ok polymorphic))
  (with-typing (results params polymorphic)
      ("(block (result i32) (br 0 (i32.const 1)) (i32.const 2))")
    (ok (vts= results '(:i32)))
    (ok (null params))
    (ok (null polymorphic) "a branch inside a block leaves the sequence reachable")))

(deftest type-instructions-unresolvable-need
  (let ((c (validation-error-of (type-instructions (instrs "drop")))))
    (ok c "drop on an empty sequence")
    (ok (and c (eq :drop (error-op c)))))
  (let ((c (validation-error-of (type-instructions (instrs "select")))))
    (ok c "select with no value operands")
    (ok (and c (eq :select (error-op c))))))

(deftest type-instructions-results-key
  (ok (validation-error-of (type-instructions (instrs "(return (i32.const 1))")))
      "return needs :results")
  (ok (validation-error-of (type-instructions (instrs "(br 0 (i32.const 1))")))
      "br to the outermost label needs :results")
  (with-typing (results params polymorphic)
      ("(return (i32.const 1))" :results (list (vt :i32)))
    (ok (vts= results '(:i32)))
    (ok (null params))
    (ok polymorphic "after return"))
  (with-typing (results params polymorphic) ("(i32.const 1)" :results (list (vt :i32)))
    (ok (vts= results '(:i32)))
    (ok (null polymorphic)))
  (with-typing (results params polymorphic) ("" :results (list (vt :i32)))
    (ok (vts= params '(:i32)) "a result the sequence does not push is a param"))
  (let ((c (validation-error-of
            (type-instructions (instrs "(i64.const 1)") :results (list (vt :i32))))))
    (ok (error-message-starts "type mismatch" c))
    (ok (and c (vts= (wasm-validation-error-expected c) '(:i32))))
    (ok (and c (vts= (wasm-validation-error-actual c) '(:i64))))))

(deftest type-instructions-error-slots
  (let* ((code (instrs "(i32.add (i32.const 1) (f32.const 2))"))
         (c (validation-error-of (type-instructions code))))
    (ok c "type mismatch signalled")
    (when c
      (ok (error-message-starts "type mismatch" c))
      (ok (null (wasm-validation-error-field c)) "no field")
      (ok (null (wasm-validation-error-index c)) "no index")
      (ok (eq (third code) (wasm-validation-error-instruction c)) "the i32.add node")
      (ok (equal '(:instructions 2) (wasm-validation-error-path c)))
      (ok (vts= (wasm-validation-error-expected c) '(:i32 :i32)))
      (ok (vts= (wasm-validation-error-actual c) '(:i32 :f32)))
      (ok (mentions-all c "i32.add" "type mismatch" "[i32 i32]" "[i32 f32]")
          (princ-to-string c)))))

;;; validate-module

(deftest validate-module-valid
  (let ((ctx (context-module)))
    (ok (eq ctx (validate-module ctx)) "returns the module")))

(deftest validate-module-error-slots
  (let* ((mod (m "(module (func $ok) (func $bad (result i32) (i32.add (i32.const 1) (f32.const 2))))"))
         (bad (second (module-funcs mod)))
         (c (validation-error-of (validate-module mod))))
    (ok c "refused")
    (when c
      (ok (error-message-starts "type mismatch" c))
      (ok (eq bad (wasm-validation-error-field c)) "the func node")
      (ok (= 1 (idx-value (wasm-validation-error-index c))) "func index 1")
      (ok (equal "bad" (idx-name (wasm-validation-error-index c))) "its name")
      (ok (eq (third (func-body bad)) (wasm-validation-error-instruction c)) "the i32.add node")
      (ok (equal '(:body 2) (wasm-validation-error-path c)))
      (ok (vts= (wasm-validation-error-expected c) '(:i32 :i32)))
      (ok (vts= (wasm-validation-error-actual c) '(:i32 :f32)))
      (ok (mentions-all c "func 1" "$bad" "i32.add" "type mismatch" "[i32 i32]" "[i32 f32]")
          (princ-to-string c)))))

(deftest validate-module-error-paths
  (let ((c (validation-error-of
            (validate-module
             (m "(module (func (if (i32.const 1) (then nop) (else (drop (i32.add (i32.const 1) (i64.const 2)))))))")))))
    (ok (and c (equal '(:body 1 :else 2) (wasm-validation-error-path c))) "else arm")
    (ok (and c (eq :i32.add (error-op c)))))
  (let ((c (validation-error-of
            (validate-module (m "(module (func (block nop (drop (i32.eqz (f32.const 0))))))")))))
    (ok (and c (equal '(:body 0 2) (wasm-validation-error-path c))) "block body")
    (ok (and c (eq :i32.eqz (error-op c)))))
  (let ((c (validation-error-of (validate-module (m "(module (func $r (result i32) (i64.const 1)))")))))
    (ok (error-message-starts "type mismatch" c) "end of body")
    (when c
      (ok (null (wasm-validation-error-instruction c)) "no instruction at the end")
      (ok (equal '(:body 1) (wasm-validation-error-path c)))
      (ok (vts= (wasm-validation-error-expected c) '(:i32)))
      (ok (vts= (wasm-validation-error-actual c) '(:i64)))
      (ok (mentions-all c "func 0" "$r" "[i32]" "[i64]") (princ-to-string c))))
  (let* ((mod (m "(module (global $x i32 (f32.const 0)))"))
         (c (validation-error-of (validate-module mod))))
    (ok (error-message-starts "type mismatch" c) "global init")
    (when c
      (ok (eq (first (module-globals mod)) (wasm-validation-error-field c)))
      (ok (= 0 (idx-value (wasm-validation-error-index c))))
      (ok (equal "x" (idx-name (wasm-validation-error-index c))))
      (ok (equal '(:init 1) (wasm-validation-error-path c)))
      (ok (mentions-all c "global 0" "$x") (princ-to-string c)))))

(deftest validate-module-skip-field
  (let* ((mod (m "(module (func $a (result i32) (i64.const 1)) (func $b) (func $c (drop)))"))
         (seen '())
         (restarts '())
         (result (handler-bind ((error (lambda (c)
                                         (when (validation-error-p c)
                                           (push c seen)
                                           (push (find-restart 'skip-field c) restarts)
                                           (skip-field c)))))
                   (validate-module mod))))
    (ok (eq mod result) "goes on and returns the module")
    (ok (equal '(0 2) (mapcar (lambda (c) (idx-value (wasm-validation-error-index c)))
                              (reverse seen)))
        "one condition per bad func")
    (ok (and restarts (every #'identity restarts)) "skip-field visible with the condition")))

(defun skipped-indices (function)
  "The index of each field FUNCTION reports, NIL for a rec group, each skipped."
  (let ((seen '()))
    (handler-bind ((wasm-validation-error
                     (lambda (c)
                       (let ((index (wasm-validation-error-index c)))
                         (push (and index (idx-value index)) seen))
                       (skip-field c))))
      (funcall function))
    (nreverse seen)))

(deftest duplicate-exports-by-entry-point
  (let ((exports "(export `a` (func 0)) (export `b` (func 0)) (export `a` (func 0)) (export `a` (func 0))"))
    (ok (equal '(2 3) (skipped-indices
                       (lambda () (validate-module (m (format nil "(module (func) ~A)" exports))))))
        "a whole module: each one after the first")
    (let ((mod (m "(module (func))")))
      (ok (equal '(0 2 3) (skipped-indices
                           (lambda () (validate-fields (new-fields exports mod) mod))))
          "fields: every one that shares its name"))))

(deftest type-indices-end-at-the-rec-group
  (flet ((bad (text) (skipped-indices (lambda () (validate-module (m text))))))
    (ok (equal '() (bad "(module (type (func)) (rec (type (struct (field (ref 2)))) (type (struct (field (ref 1))))))"))
        "types of one group name each other")
    (ok (equal '(nil) (bad "(module (type (func)) (rec (type (struct)) (type (struct (field (ref 3))))) (type (struct)))"))
        "a type after the group: the group is reported")
    (ok (equal '(0) (bad "(module (type (struct (field (ref 1)))) (type (struct)))"))
        "a type alone is a group of one")))

(deftest validate-fields-type-of-the-module
  (let ((mod (m "(module (rec (type (struct (field (ref 1)))) (type (struct (field (ref 0)))))
                         (type (sub (struct))) (type (sub 2 (struct (field i32)))))")))
    (ok (equal '() (skipped-indices (lambda () (validate-fields (module-fields mod) mod))))
        "a type listed twice keeps its first index")))

(deftest validate-module-messages
  (loop for (wat message)
          in '(("(module (func) (export `a` (func 0)) (export `a` (func 0)))" "duplicate export name")
               ("(module (func (param i32)) (start 0))" "start function")
               ("(module (global i32 (i32.const 0)) (func (global.set 0 (i32.const 1))))"
                "immutable global")
               ("(module (func $f) (func (drop (ref.func $f))))" "undeclared function reference")
               ("(module (memory 1) (func (drop (i32.load align=8 (i32.const 0)))))"
                "alignment must not be larger than natural")
               ("(module (memory 2 1))" "size minimum must not be greater than maximum")
               ("(module (memory 65537))" "memory size must be at most 65536 pages (4GiB)"))
        do (ok (error-message-starts message (validation-error-of (validate-module (m wat))))
               (format nil "~A: ~A" wat message))))

(deftest val-type-matches
  (ok (typep #'val-type-matches-p 'generic-function) "a generic function")
  (ok (val-type-matches-p (vt :i32) (vt :i32)) "fresh objects, same type")
  (ok (not (val-type-matches-p (vt :i32) (vt :i64))))
  (ok (val-type-matches-p (vt :funcref) (vt :funcref)))
  (ok (not (val-type-matches-p (vt :funcref) (vt :externref))))
  (ok (not (val-type-matches-p (vt :i32) (vt :funcref)))))

;;; validate-fields

(deftest validate-fields-adds-func
  (let* ((ctx (context-module))
         (count (length (module-fields ctx)))
         (fields (new-fields "(func $twice (param i32) (result i32) (call $add (local.get 0) (local.get 0)))" ctx)))
    (ok (eq fields (validate-fields fields ctx)) "returns FIELDS")
    (ok (= count (length (module-fields ctx))) "context not modified")))

(deftest validate-fields-single-field
  (let* ((ctx (context-module))
         (field (first (new-fields "(global $h i32 (i32.const 3))" ctx))))
    (ok (eq field (validate-fields field ctx)) "one field in, the same field out")))

(deftest validate-fields-inline-export
  (let ((ctx (context-module)))
    (ok (validate-fields (new-fields "(func $f (export `f`) (result i32) (call $f))" ctx) ctx)
        "a func, its export, a call to itself")
    (let* ((fields (new-fields "(func $h (export `add`))" ctx))
           (c (validation-error-of (validate-fields fields ctx))))
      (ok (error-message-starts "duplicate export name" c))
      (ok (and c (eq (second fields) (wasm-validation-error-field c))) "names the export"))))

(deftest validate-fields-body-error
  (let* ((ctx (context-module))
         (fields (new-fields "(func $bad (result i32) (i32.add (i32.const 1) (f32.const 2)))" ctx))
         (c (validation-error-of (validate-fields fields ctx))))
    (ok c "refused")
    (when c
      (ok (error-message-starts "type mismatch" c))
      (ok (eq (first fields) (wasm-validation-error-field c)))
      (ok (= 1 (idx-value (wasm-validation-error-index c))) "index after the module's funcs")
      (ok (equal "bad" (idx-name (wasm-validation-error-index c))))
      (ok (eq :i32.add (error-op c)))
      (ok (equal '(:body 2) (wasm-validation-error-path c)))
      (ok (mentions-all c "func 1" "$bad" "i32.add" "[i32 i32]" "[i32 f32]")
          (princ-to-string c)))))

(deftest validate-fields-unknown-index
  (let ((ctx (context-module)))
    (loop for (wat message op)
            in '(("(func $h (call 9))" "unknown function 9" :call)
                 ("(export `x` (func 7))" "unknown function 7" nil)
                 ("(global $h i32 (global.get 5))" "unknown global 5" :global.get)
                 ("(func (drop (table.size 0)))" "unknown table 0" :table.size))
          do (let ((c (validation-error-of (validate-fields (new-fields wat ctx) ctx))))
               (ok (error-message-starts message c) (format nil "~A: ~A" wat message))
               (ok (and c (eq op (error-op c))) (format nil "~A: instruction ~A" wat op))))))

(deftest validate-fields-declared-references
  (let ((ctx (context-module)))
    (ok (validate-fields (new-fields "(func (drop (ref.func $add)))" ctx) ctx)
        "an exported function is declared")
    (ok (error-message-starts "undeclared function reference"
                              (validation-error-of
                               (validate-fields (new-fields "(func $z) (func (drop (ref.func $z)))" ctx)
                                                ctx))))))

(deftest validate-fields-start
  (let ((ctx (context-module)))
    (ok (error-message-starts "start function"
                              (validation-error-of (validate-fields (new-fields "(start $add)" ctx) ctx)))
        "start needs [] -> []")
    (ok (validate-fields (new-fields "(func $init) (start $init)" ctx) ctx))))

(deftest validate-fields-import-after-definition
  (let ((ctx (context-module)))
    (ok (error-message-starts "import after function"
                              (validation-error-of
                               (validate-fields (new-fields "(import `m` `f` (func))") ctx)))
        "a func import would renumber the defined funcs")
    (ok (validate-fields (new-fields "(import `m` `t` (table 1 funcref))") ctx)
        "no table is defined yet")))

(defparameter *caller-wat*
  "(module (func $f (result i32) (i32.const 1)) (func $g (result i32) (call $f)))")

(deftest validate-fields-redefine-same-type
  (let* ((mod (m *caller-wat*))
         (old (first (module-funcs mod)))
         (new (first (new-fields "(func $f (result i32) (i32.const 2))"))))
    (ok (validate-fields (list new) mod :replaces (list (cons new old))) "same type")
    (let* ((bad (first (new-fields "(func $f (result i32) (i64.const 2))")))
           (c (validation-error-of (validate-fields (list bad) mod :replaces (list (cons bad old))))))
      (ok (and c (eq bad (wasm-validation-error-field c))) "the new body is checked")
      (ok (and c (= 0 (idx-value (wasm-validation-error-index c))))
          "the redefinition takes the old index"))))

(deftest validate-fields-redefine-changed-type
  (let* ((mod (m *caller-wat*))
         (old (first (module-funcs mod)))
         (caller (second (module-funcs mod)))
         (new (first (new-fields "(func $f (result i64) (i64.const 2))")))
         (c (validation-error-of (validate-fields (list new) mod :replaces (list (cons new old))))))
    (ok c "the caller no longer validates")
    (when c
      (ok (eq caller (wasm-validation-error-field c)) "names the caller")
      (ok (= 1 (idx-value (wasm-validation-error-index c))))
      (ok (equal "g" (idx-name (wasm-validation-error-index c))))
      (ok (error-message-starts "type mismatch" c))
      (ok (vts= (wasm-validation-error-expected c) '(:i32)))
      (ok (vts= (wasm-validation-error-actual c) '(:i64)))
      (ok (mentions-all c "func 1" "$g") (princ-to-string c))))
  (let* ((mod (m "(module (func $f (result i32) (i32.const 1)))"))
         (old (first (module-funcs mod)))
         (new (first (new-fields "(func $f (result i64) (i64.const 2))"))))
    (ok (validate-fields (list new) mod :replaces (list (cons new old)))
        "a changed type with no users")))
