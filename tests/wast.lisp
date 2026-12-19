(in-package #:wasm-protocol/tests)

(defparameter *script*
  "(module $M (func (export `f`) (param i32) (result i32) local.get 0))
(register `m` $M)
(assert_return (invoke $M `f` (i32.const 3)) (i32.const 3))
(assert_return (invoke `g`) (f32.const nan:canonical))
;; a comment between commands
(invoke `f` (i32.const 1))
(get `g`)
(assert_trap (invoke `f` (i32.const 0)) `unreachable`)
(assert_malformed (module quote `(func` ` i32.bogus)`) `unknown operator`)
(assert_invalid (module (func (result i32))) `type mismatch`)
(module binary `\\00asm` `\\01\\00\\00\\00`)
(assert_exhaustion (invoke `f` (i32.const 0)) `call stack exhausted`)
(assert_unlinkable (module (import `x` `y` (func))) `unknown import`)
(assert_return (get $M `g`) (f64.const nan:arithmetic))
(assert_return (invoke `r` (ref.extern 1)) (ref.extern 1))
(assert_uninstantiable (module (func $s unreachable) (start $s)) `unreachable`)
")

(defun script ()
  (read-wast (w *script*)))

(defun octets-of (string)
  (map '(vector (unsigned-byte 8)) #'char-code string))

(deftest wast-command-kinds
  (let ((cs (script)))
    (ok (equal '(:module :register :assert-return :assert-return :invoke :get
                 :assert-trap :assert-malformed :assert-invalid :module
                 :assert-exhaustion :assert-unlinkable :assert-return
                 :assert-return :assert-uninstantiable)
               (mapcar #'wast-command-kind cs)))
    (ok (equal '(1 2 3 4 6 7 8 9 10 11 12 13 14 15 16)
               (mapcar #'wast-command-line cs)))
    (ok (every (lambda (c) (typep c 'wast-command)) cs))))

(deftest wast-modules
  (let ((cs (script)))
    (let ((c (first cs)))
      (ok (eq :text (wast-command-module-form c)))
      (ok (equal "M" (wast-command-module-name c)))
      (ok (typep (wast-command-module c) 'wasm-module))
      (ok (= 1 (length (module-exports (wast-command-module c))))))
    (let ((c (second cs)))
      (ok (equal "m" (wast-command-name c)))
      (ok (equal "M" (wast-command-module-name c))))
    (let ((c (eighth cs)))
      (ok (eq :quote (wast-command-module-form c)))
      (ok (null (wast-command-module c)) "quote modules are not parsed")
      (ok (equalp (octets-of "(func i32.bogus)") (wast-command-module-source c)))
      (ok (equal "unknown operator" (wast-command-message c))))
    (let ((c (ninth cs)))
      (ok (typep (wast-command-module c) 'wasm-module))
      (ok (equal "type mismatch" (wast-command-message c))))
    (let ((c (tenth cs)))
      (ok (eq :binary (wast-command-module-form c)))
      (ok (null (wast-command-module c)))
      (ok (equalp (bytes 0 97 115 109 1 0 0 0) (wast-command-module-source c))))
    (let ((c (nth 14 cs)))
      (ok (typep (wast-command-module c) 'wasm-module)))))

(deftest wast-actions-and-results
  (let ((cs (script)))
    (let* ((c (third cs))
           (a (wast-command-action c)))
      (ok (typep a 'wast-action))
      (ok (eq :invoke (wast-action-kind a)))
      (ok (equal "M" (wast-action-module a)))
      (ok (equal "f" (wast-action-name a)))
      (ok (equal '(:i32.const) (ops (wast-action-args a))))
      (ok (equal '(3) (instruction-args (first (wast-action-args a)))))
      (ok (equal '((3)) (mapcar #'instruction-args (wast-command-expected c)))))
    (let ((c (fourth cs)))
      (ok (null (wast-action-module (wast-command-action c))))
      (ok (null (wast-action-args (wast-command-action c))))
      (ok (equal '(:f32.const) (ops (wast-command-expected c))))
      (ok (equal '(:nan-canonical) (instruction-args (first (wast-command-expected c))))))
    (let ((c (fifth cs)))
      (ok (eq :invoke (wast-action-kind (wast-command-action c)))))
    (let ((c (sixth cs)))
      (ok (eq :get (wast-action-kind (wast-command-action c))))
      (ok (equal "g" (wast-action-name (wast-command-action c)))))
    (let ((c (seventh cs)))
      (ok (equal "unreachable" (wast-command-message c))))
    (let ((c (nth 12 cs)))
      (ok (eq :get (wast-action-kind (wast-command-action c))))
      (ok (equal "M" (wast-action-module (wast-command-action c))))
      (ok (equal '(:nan-arithmetic) (instruction-args (first (wast-command-expected c))))))
    (let ((c (nth 13 cs)))
      (ok (equal '(:ref.extern) (ops (wast-action-args (wast-command-action c)))))
      (ok (equal '((1)) (mapcar #'instruction-args (wast-command-expected c)))))))

(deftest wast-inline-module-script
  (let ((cs (read-wast (fixture "inline-module.wast"))))
    (ok (= 1 (length cs)))
    (ok (eq :module (wast-command-kind (first cs))))
    (ok (= 2 (length (module-funcs (wast-command-module (first cs))))))))

(deftest wast-malformed-script
  (ok (syntax-error-of (read-wast "(assert_return (invoke \"f\")")))
  (ok (syntax-error-of (read-wast "(assert_bogus (module))"))))

;;; The spec suite

(defun fixture-name (path)
  (file-namestring path))

(defun suite-modules (commands)
  "Modules a reader must take: text modules, and quote modules outside assert_malformed."
  (loop for c in commands
        for form = (wast-command-module-form c)
        when (eq form :text)
          collect (wast-command-module c)
        when (and (eq form :quote) (not (eq :assert-malformed (wast-command-kind c))))
          collect (read-wat (wast-command-module-source c))))

(defun first-failure (path style)
  "NIL when every module of PATH round-trips in STYLE, else a description."
  (handler-case
      (loop for mod in (suite-modules (read-wast path))
            for n from 0
            unless (round-trip-p mod style)
              return (format nil "module ~D does not round-trip" n))
    (error (c) (format nil "~A" c))))

(deftest spec-suite-fixtures-present
  (ok (= 90 (length (fixture-files))))
  (ok (probe-file (fixture "SOURCE")))
  (ok (probe-file (fixture "LICENSE"))))

(deftest spec-suite-reads
  (dolist (path (fixture-files))
    (let ((result (handler-case (progn (read-wast path) nil)
                    (error (c) (format nil "~A" c)))))
      (ok (null result) (format nil "~A reads: ~A" (fixture-name path) result)))))

(deftest spec-suite-round-trip-folded
  (dolist (path (fixture-files))
    (let ((failure (first-failure path :folded)))
      (ok (null failure) (format nil "~A folded: ~A" (fixture-name path) failure)))))

(deftest spec-suite-round-trip-flat
  (dolist (path (fixture-files))
    (let ((failure (first-failure path :flat)))
      (ok (null failure) (format nil "~A flat: ~A" (fixture-name path) failure)))))

(defun malformed-quotes (path)
  (loop for c in (read-wast path)
        when (and (eq :assert-malformed (wast-command-kind c))
                  (eq :quote (wast-command-module-form c)))
          collect c))

(deftest spec-suite-assert-malformed
  (let ((total 0))
    (dolist (path (fixture-files))
      (let ((missed (handler-case
                        (loop for c in (remove-if (lambda (c) (superseded-p path (wast-command-line c)))
                                                  (malformed-quotes path))
                              do (incf total)
                              unless (syntax-error-of (read-wat (wast-command-module-source c)))
                                collect (wast-command-line c))
                      (error (c) (list (format nil "~A" c))))))
        (ok (null missed)
            (format nil "~A: assert_malformed not signalled at lines ~{~A~^, ~}"
                    (fixture-name path) missed))))
    (ok (> total 500) (format nil "~D quote cases seen" total))))
