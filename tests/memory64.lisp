(in-package #:wasm-protocol/tests)

;;; WebAssembly 3.0 slice 1 (wasm-protocol#30): multiple memories, 64-bit
;;; memories and tables in the model, text, binary and validator.

(defun first-insn (string op)
  (find-op op (func-body (first (module-funcs (m string))))))

(defun validation-message (module)
  "The message of the WASM-VALIDATION-ERROR validating MODULE signals, or NIL."
  (handler-case (progn (validate-module module) nil)
    (wasm-validation-error (e) (wasm-validation-error-message e))))

(defun contains-octets (needle haystack)
  (and (search needle haystack) t))

(deftest memory64-limits-read
  (let ((mem (first (module-memories (m "(module (memory $m i64 1 2))")))))
    (ok (eq :i64 (limits-address-type (memory-limits mem))))
    (ok (= 1 (limits-min (memory-limits mem))))
    (ok (= 2 (limits-max (memory-limits mem)))))
  (let ((tab (first (module-tables (m "(module (table i64 10 funcref))")))))
    (ok (eq :i64 (limits-address-type (table-limits tab))))
    (ok (= 10 (limits-min (table-limits tab)))))
  (let ((mem (first (module-memories (m "(module (memory 1))")))))
    (ok (eq :i32 (limits-address-type (memory-limits mem))) "i32 stays the default"))
  (let ((desc (import-desc (first (module-imports (m "(module (import `a` `b` (memory i64 1)))"))))))
    (ok (eq :i64 (limits-address-type (memory-limits desc))) "imported memory")))

(deftest memory64-inline-data
  (let* ((module (m "(module (memory i64 (data `abc`)))"))
         (data (first (module-datas module))))
    (ok (eq :i64 (limits-address-type (memory-limits (first (module-memories module))))))
    (ok (equal '(:i64.const) (ops (data-offset data))) "offset of an i64 memory is i64")))

(deftest memory-index-on-memarg
  (let* ((text "(module (memory 1) (memory $b 1)
  (func (drop (i32.load $b offset=4 (i32.const 0))) (i64.store 1 (i32.const 0) (i64.const 1))))")
         (load (first-insn text :i32.load))
         (store (first-insn text :i64.store)))
    (ok (= 1 (idx-value (memarg-memory (first (instruction-args load))))))
    (ok (equal "b" (idx-name (memarg-memory (first (instruction-args load))))))
    (ok (= 4 (memarg-offset (first (instruction-args load)))))
    (ok (= 1 (idx-value (memarg-memory (first (instruction-args store))))))
    (ok (null (idx-name (memarg-memory (first (instruction-args store))))))))

(deftest memory-index-on-memory-instructions
  (let ((text "(module (memory $a 1) (memory $b 1) (data $d `x`)
  (func (drop (memory.size $b)) (drop (memory.grow $b (i32.const 1)))
        (memory.fill $b (i32.const 0) (i32.const 0) (i32.const 0))
        (memory.copy $a $b (i32.const 0) (i32.const 0) (i32.const 0))
        (memory.init $b $d (i32.const 0) (i32.const 0) (i32.const 0))))"))
    (flet ((args (op) (mapcar #'idx-value (instruction-args (first-insn text op)))))
      (ok (equal '(1) (args :memory.size)))
      (ok (equal '(1) (args :memory.grow)))
      (ok (equal '(1) (args :memory.fill)))
      (ok (equal '(0 1) (args :memory.copy)))
      (ok (equal '(1 0) (args :memory.init))))
    (ok (null (validation-message (m text))))))

(deftest memory64-printer
  (ok (contains "(memory $m i64 1 2)" (printed "(module (memory $m i64 1 2))")))
  (ok (contains "(table i64 10 funcref)" (printed "(module (table i64 10 funcref))")))
  (ok (contains "i32.load $b offset=4"
                (printed "(module (memory $a 1) (memory $b 1)
  (func (drop (i32.load $b offset=4 (i32.const 0)))))" :style :flat)))
  (ok (not (contains "i32.load 0"
                     (printed "(module (memory 1) (func (drop (i32.load (i32.const 0)))))"
                              :style :flat)))
      "memory 0 without a name is not written")
  (dolist (text '("(module (memory $m i64 1 2) (memory 3) (func (drop (i64.load $m (i64.const 0)))
  (drop (i32.load 1 (i32.const 0))) (drop (memory.size 1)) (memory.copy $m 1 (i64.const 0) (i32.const 0) (i32.const 0))))"
                  "(module (table $t i64 1 funcref) (func (drop (table.size $t)) (drop (table.get $t (i64.const 0)))))"))
    (ok (round-trip-p (m text) :folded))
    (ok (round-trip-p (m text) :flat))))

(deftest memory64-binary
  (ok (equalp (octets *header* (bytes 5 3 1 4 1)) (write-wasm (m "(module (memory i64 1))") :names nil :comments nil))
      "limits flag 0x04: i64, no max")
  (ok (equalp (octets *header* (bytes 5 4 1 5 1 2)) (write-wasm (m "(module (memory i64 1 2))") :names nil :comments nil))
      "limits flag 0x05: i64 with max")
  (let ((octets (write-wasm (m "(module (memory 1) (memory $b 1)
  (func (drop (i32.load $b offset=4 (i32.const 0)))))") :names nil :comments nil)))
    (ok (contains-octets (bytes #x28 #x42 1 4) octets)
        "i32.load: align 2 with bit 6 set, memory index 1, offset 4"))
  (dolist (text '("(module (memory 1) (memory $b i64 1) (func (drop (memory.size $b)) (drop (i64.load $b offset=4294967296 (i64.const 0)))))"
                  "(module (table $t i64 1 funcref) (func (drop (table.size $t))))"))
    (let ((module (m text)))
      (ok (wasm-equal (read-wasm (write-wasm module)) (module-binary-form module))))))

(deftest memory64-binary-malformed
  (ok (binary-error-of (read-wasm (octets *header* (bytes 5 3 1 2 1))))
      "limits flag 0x02 (shared) is malformed")
  (ok (binary-error-of (read-wasm (octets *header* (bytes 5 3 1 8 1))))
      "unknown limits flag"))

(deftest memory64-validation
  (ok (null (validation-message (m "(module (memory 0) (memory 0) (memory i64 0))")))
      "any number of memories")
  (ok (equal "type mismatch"
             (validation-message (m "(module (memory i64 1) (func (drop (i32.load (i32.const 0)))))")))
      "an i64 memory takes an i64 address")
  (ok (null (validation-message (m "(module (memory i64 1) (func (drop (i32.load (i64.const 0))) (drop (memory.grow (i64.const 1)))))"))))
  (ok (starts-with "unknown memory"
                   (validation-message (m "(module (memory 1) (func (drop (i32.load 1 (i32.const 0)))))"))))
  (ok (null (validation-message (m "(module (memory $a i64 1) (memory $b 1)
  (func (memory.copy $a $b (i64.const 0) (i32.const 0) (i32.const 0))))")))
      "memory.copy i64 <- i32: length i32")
  (ok (equal "type mismatch"
             (validation-message (m "(module (memory $a i64 1) (memory $b 1)
  (func (memory.copy $a $b (i64.const 0) (i32.const 0) (i64.const 0))))"))))
  (ok (null (validation-message (m "(module (table i64 1 funcref) (func (drop (table.get 0 (i64.const 0)))))"))))
  (ok (null (validation-message (m "(module (memory i64 65537))"))) "i64 memories go past 65536 pages")
  (ok (starts-with "memory size" (validation-message (m "(module (memory 65537))")))))

(deftest wast-module-definition-and-instance
  (let ((cs (read-wast (w "(module definition $M (memory 1))
(module instance $I $M)
(module instance)
(module definition (memory i64 1))"))))
    (ok (equal '(:module-definition :module-instance :module-instance :module-definition)
               (mapcar #'wast-command-kind cs)))
    (ok (equal "M" (wast-command-module-name (first cs))))
    (ok (typep (wast-command-module (first cs)) 'wasm-module))
    (ok (equal "I" (wast-command-module-name (second cs))))
    (ok (equal "M" (wast-command-name (second cs))))
    (ok (null (wast-command-module-name (third cs))))
    (ok (null (wast-command-name (third cs))))
    (ok (null (wast-command-module-name (fourth cs))))))
