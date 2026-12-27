(in-package #:wasm-protocol/engine-tests)

;;; Slice 4: instantiation, imports and link errors.

(defparameter *provider-wat*
  "(module
     (func (export `f`) (param i32) (result i32) (local.get 0))
     (global (export `g`) i32 (i32.const 5))
     (global (export `mg`) (mut i32) (i32.const 6))
     (memory (export `mem`) 1 3)
     (table (export `tab`) 2 4 funcref))")

(deftest instantiate-returns-an-instance
  (let* ((engine (engine))
         (module (module-of "(module (func (export `a`)) (memory (export `m`) 1)
                                     (global (export `g`) i32 (i32.const 1)) (table (export `t`) 1 funcref))"))
         (instance (instantiate engine module)))
    (ok (typep instance 'wasm-instance))
    (ok (eq engine (instance-engine instance)))
    (ok (eq module (instance-module instance)))
    (ok (equal '("a" "m" "g" "t") (mapcar #'car (instance-exports instance))) "exports in order")
    (ok (equal '(:func :memory :global :table)
               (mapcar (lambda (entry) (extern-kind (cdr entry))) (instance-exports instance))))
    (ok (eq (cdr (assoc "m" (instance-exports instance) :test #'string=))
            (instance-export instance "m"))
        "instance-export looks up instance-exports")
    (ok (null (instance-export instance "nope")))
    (ok (typep (instance-export instance "a") 'function-extern))
    (ok (typep (instance-export instance "m") 'memory-extern))
    (ok (typep (instance-export instance "g") 'global-extern))
    (ok (typep (instance-export instance "t") 'table-extern))))

(deftest instantiate-validates
  (let ((bad "(module (func (export `f`) (result i32) (i64.const 1)))"))
    (ok (typep (caught (inst bad)) 'wasm-validation-error) "validated by default")
    (ok (typep (inst bad :validate nil) 'wasm-instance) ":validate nil skips it")))

(deftest imports-from-host-functions-and-instances
  (let* ((engine (engine))
         (provider (inst *provider-wat* :engine engine))
         (h (host '(:i32) '(:i32) (lambda (x) (* 2 x))))
         (instance (inst "(module
                            (import `p` `f` (func $f (param i32) (result i32)))
                            (import `h` `twice` (func $twice (param i32) (result i32)))
                            (import `p` `g` (global $g i32))
                            (import `p` `mem` (memory 1))
                            (import `p` `tab` (table 1 funcref))
                            (func (export `both`) (param i32) (result i32)
                              (i32.add (call $f (local.get 0)) (call $twice (global.get $g)))))"
                         :engine engine
                         :imports `(("p" . ,provider)
                                    ("h" . (("twice" . ,h)))))))
    (ok (equal '(13) (invoke instance "both" '(3))) "3 + 2*5")
    (ok (eq h (instance-extern instance :func 1)) "imports come first, as linked")
    (ok (eq (instance-export provider "f") (instance-extern instance :func 0)))
    (ok (eq (instance-export provider "mem") (instance-extern instance :memory 0)))
    (ok (eq (instance-export provider "tab") (instance-extern instance :table 0)))
    (ok (eq (instance-export provider "g") (instance-extern instance :global 0)))
    (ok (null (instance-extern instance :func 3)) "out of range is NIL")))

(deftest first-provider-wins
  (let ((instance (inst "(module (import `h` `v` (func $v (result i32)))
                                 (func (export `v`) (result i32) (call $v)))"
                        :imports `(("h" . (("v" . ,(host '() '(:i32) (lambda () 1)))))
                                   ("h" . (("v" . ,(host '() '(:i32) (lambda () 2)))))))))
    (ok (equal '(1) (invoke instance "v" '())))))

(defun link-error (text imports)
  (caught (inst text :imports imports)))

(deftest unknown-imports
  (let* ((provider (inst *provider-wat*))
         (text "(module (import `p` `nope` (func)))")
         (module-missing (link-error text '()))
         (name-missing (link-error text `(("p" . ,provider))))
         (alist-missing (link-error text '(("p" . (("other" . nil)))))))
    (dolist (c (list module-missing name-missing alist-missing))
      (ok (typep c 'wasm-link-error))
      (ok (and (typep c 'wasm-link-error)
               (equal "unknown import" (wasm-link-error-message c))
               (null (wasm-link-error-extern c)))))
    (ok (and (typep name-missing 'wasm-link-error)
             (equal "nope" (import-name (wasm-link-error-import name-missing)))))
    (ok (and (typep name-missing 'wasm-link-error)
             (starts-with "unknown import" (princ-to-string name-missing))
             (search "\"nope\"" (princ-to-string name-missing))))))

(deftest link-error-import-is-the-modules-node
  (let* ((module (module-of "(module (import `p` `x` (func)))"))
         (c (caught (instantiate (engine) module))))
    (ok (and (typep c 'wasm-link-error)
             (eq (first (module-imports module)) (wasm-link-error-import c))))))

(defparameter *incompatible*
  '(("kind" "(import `p` `g` (func))")
    ("func params" "(import `p` `f` (func (param i64) (result i32)))")
    ("func results" "(import `p` `f` (func (param i32)))")
    ("global type" "(import `p` `g` (global i64))")
    ("global mutability" "(import `p` `g` (global (mut i32)))")
    ("global mutability, other way" "(import `p` `mg` (global i32))")
    ("memory min" "(import `p` `mem` (memory 2))")
    ("memory max" "(import `p` `mem` (memory 1 2))")
    ("table min" "(import `p` `tab` (table 3 funcref))")
    ("table max" "(import `p` `tab` (table 1 3 funcref))")
    ("table ref type" "(import `p` `tab` (table 1 externref))"))
  "(what import) pairs the provider does not satisfy.")

(deftest incompatible-imports
  (let ((provider (inst *provider-wat*)))
    (dolist (row *incompatible*)
      (let ((c (link-error (format nil "(module ~A)" (second row)) `(("p" . ,provider)))))
        (ok (and (typep c 'wasm-link-error)
                 (equal "incompatible import type" (wasm-link-error-message c)))
            (first row))
        (ok (and (typep c 'wasm-link-error) (wasm-link-error-extern c))
            "the extern found is in the condition")))))

(deftest compatible-imports
  (let ((provider (inst *provider-wat*)))
    (dolist (import '("(import `p` `mem` (memory 1 3))" "(import `p` `mem` (memory 0 5))"
                      "(import `p` `mem` (memory 1))" "(import `p` `tab` (table 2 funcref))"
                      "(import `p` `tab` (table 1 4 funcref))" "(import `p` `mg` (global (mut i32)))"
                      "(import `p` `f` (func (param i32) (result i32)))"))
      (ok (typep (inst (format nil "(module ~A)" import) :imports `(("p" . ,provider)))
                 'wasm-instance)
          import))
    (let ((grown (inst "(module (memory (export `m`) 1 5))")))
      (memory-grow (instance-export grown "m") 2)
      (ok (typep (inst "(module (import `p` `m` (memory 3)))" :imports `(("p" . ,grown)))
                 'wasm-instance)
          "limits use the current size"))))

(deftest link-error-use-value
  ;; The handlers sit inside VALUE-OR-CONDITION / CAUGHT: their HANDLER-CASE would
  ;; otherwise run first.
  (let* ((h (host '() '(:i32) (lambda () 9)))
         (text "(module (import `p` `v` (func $v (result i32))) (func (export `v`) (result i32) (call $v)))")
         (instance (value-or-condition
                    (handler-bind ((wasm-link-error
                                     (lambda (c)
                                       (let ((restart (find-restart 'use-value c)))
                                         (when restart (invoke-restart restart h))))))
                      (inst text)))))
    (ok (typep instance 'wasm-instance) "use-value supplies the extern")
    (ok (and (typep instance 'wasm-instance) (equal '(9) (invoke instance "v" '())))))
  (let ((c (caught
            (handler-bind ((wasm-link-error
                             (lambda (c)
                               (let ((restart (find-restart 'use-value c)))
                                 (when (and restart
                                            (equal "unknown import" (wasm-link-error-message c)))
                                   (invoke-restart restart (host '(:i32) '() (lambda (x) x))))))))
              (inst "(module (import `p` `v` (func (result i32))))")))))
    (ok (and (typep c 'wasm-link-error)
             (equal "incompatible import type" (wasm-link-error-message c)))
        "the extern given is checked again")))

(deftest instantiation-traps
  (let ((c (caught (inst "(module (memory 1) (data (i32.const 65535) `ab`))"))))
    (ok (typep c 'wasm-memory-out-of-bounds) "active data out of bounds")
    (ok (and (typep c 'wasm-trap) (starts-with "out of bounds memory access" (wasm-trap-message c)))))
  (let* ((module (module-of "(module (func $s unreachable) (start $s))"))
         (c (caught (instantiate (engine) module))))
    (ok (typep c 'wasm-unreachable) "the start function's trap")
    (ok (and (typep c 'wasm-trap) (eq (first (module-funcs module)) (wasm-trap-field c)))))
  (let ((c (caught (inst "(module (import `h` `f` (func $f)) (start $f))"
                         :imports `(("h" . (("f" . ,(host '() '() (lambda () (error "no")))))))))))
    (ok (typep c 'wasm-host-error) "a host error in start")))

(deftest long-operations-have-spans
  (let ((stack-telemetry:*telemetry-backend* (stack-telemetry:make-recording-telemetry-backend)))
    (flet ((spans () (reverse (stack-telemetry:recorded-spans stack-telemetry:*telemetry-backend*)))
           (name (span) (stack-telemetry:telemetry-span-name span)))
      (inst "(module (func))")
      (destructuring-bind (validate instantiate) (spans)
        (ok (equal '("wasm.validate" "wasm.instantiate") (mapcar #'name (list validate instantiate))))
        (ok (equal (stack-telemetry:telemetry-span-id instantiate)
                   (stack-telemetry:telemetry-span-parent-id validate))
            "the validation is inside")
        (ok (eq :ok (stack-telemetry:telemetry-span-status instantiate))))
      (caught (inst "(module (import `h` `f` (func)))"))
      (ok (eq :error (stack-telemetry:telemetry-span-status (first (last (spans))))) "a link error")
      (let ((octets (write-wasm (module-of "(module (func))"))))
        (read-wasm octets)
        (let ((span (first (last (spans)))))
          (ok (equal "wasm.read" (name span)))
          (ok (search (list "wasm.octets" (length octets)) (stack-telemetry:telemetry-span-attributes span)
                      :test #'equalp)))))))

(deftest write-wasm-has-a-span
  (let* ((stack-telemetry:*telemetry-backend* (stack-telemetry:make-recording-telemetry-backend))
         (mod (module-of "(module (func nop))"))
         (octets (write-wasm mod)))
    (reinitialize-instance (first (func-body (first (module-funcs mod)))) :op :no-such-op)
    (ok (typep (caught (write-wasm mod)) 'wasm-encode-error))
    (let ((spans (reverse (stack-telemetry:recorded-spans stack-telemetry:*telemetry-backend*))))
      (ok (equal '(("wasm.write" :ok) ("wasm.write" :error))
                 (loop for span in spans
                       collect (list (stack-telemetry:telemetry-span-name span)
                                     (stack-telemetry:telemetry-span-status span))))
          "an encode error fails its span")
      (ok (search (list "wasm.octets" (length octets))
                  (stack-telemetry:telemetry-span-attributes (first spans))
                  :test #'equalp)))))
