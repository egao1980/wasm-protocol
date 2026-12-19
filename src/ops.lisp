(in-package #:wasm-protocol)

;;; One fixed table of instructions. The reader looks mnemonics up as strings;
;;; keywords are made once, here, from the literal names in this file.

(defstruct (op-info (:constructor make-op-info (name keyword imm pops pushes align sig)))
  "NAME the spec mnemonic, KEYWORD the instruction-op, IMM the immediate kind,
POPS / PUSHES the stack shape used by the folded printer (NIL: unknown or
not foldable), ALIGN the natural alignment of loads and stores in bytes, SIG
the validator's signature row (PARAMS RESULTS) for an instruction whose typing
is fixed, NIL when the validator types it in code."
  name keyword imm pops pushes align sig)

(defvar *ops-by-name* (make-hash-table :test 'equal))
(defvar *ops-by-keyword* (make-hash-table :test 'eq))

(defun add-op (name imm pops pushes &optional align sig)
  "Add mnemonic NAME. SIG, when given, is the signature row (PARAMS RESULTS):
lists of value type designators (:i32 :i64 :f32 :f64), with :addr for the
address operand (the address type of the instruction's memory)."
  (let ((info (make-op-info name (intern (string-upcase name) :keyword)
                            imm pops pushes align sig)))
    (setf (gethash name *ops-by-name*) info
          (gethash (op-info-keyword info) *ops-by-keyword*) info)))

(defun find-op (name)
  "The op-info for mnemonic NAME, or NIL."
  (gethash name *ops-by-name*))

(defun op-info-of (keyword)
  (gethash keyword *ops-by-keyword*))

(defun op-signature (keyword)
  "The signature row (PARAMS RESULTS) of instruction KEYWORD, or NIL."
  (let ((info (op-info-of keyword)))
    (and info (op-info-sig info))))

(defun op-name (keyword)
  (let ((info (op-info-of keyword)))
    (if info (op-info-name info) (string-downcase (symbol-name keyword)))))

(defun build-op-table ()
  (clrhash *ops-by-name*)
  (clrhash *ops-by-keyword*)
  ;; control
  (add-op "unreachable" :none nil nil)
  (add-op "nop" :none 0 0 nil '(() ()))
  (add-op "block" :block nil nil)
  (add-op "loop" :loop nil nil)
  (add-op "if" :if 1 nil)
  (add-op "br" :label nil nil)
  (add-op "br_if" :label 1 nil)
  (add-op "br_table" :br-table 1 nil)
  (add-op "return" :none nil nil)
  (add-op "call" :func nil nil)
  (add-op "call_indirect" :call-indirect nil nil)
  (add-op "return_call" :func nil nil)
  (add-op "return_call_indirect" :call-indirect nil nil)
  (add-op "call_ref" :type nil nil)
  (add-op "return_call_ref" :type nil nil)
  (add-op "br_on_null" :label 1 nil)
  (add-op "br_on_non_null" :label 1 nil)
  (add-op "throw" :tag nil nil)
  (add-op "throw_ref" :none 1 nil)
  (add-op "try_table" :try-table nil nil)
  ;; references
  (add-op "ref.null" :heap-type 0 1)
  (add-op "ref.is_null" :none 1 1)
  (add-op "ref.func" :func 0 1)
  (add-op "ref.as_non_null" :none 1 1)
  (add-op "ref.extern" :ref-extern 0 1)
  ;; parametric
  (add-op "drop" :none 1 0)
  (add-op "select" :select 3 1)
  ;; variables
  (add-op "local.get" :local 0 1)
  (add-op "local.set" :local 1 0)
  (add-op "local.tee" :local 1 1)
  (add-op "global.get" :global 0 1)
  (add-op "global.set" :global 1 0)
  ;; tables
  (add-op "table.get" :table 1 1)
  (add-op "table.set" :table 2 0)
  (add-op "table.size" :table 0 1)
  (add-op "table.grow" :table 2 1)
  (add-op "table.fill" :table 3 0)
  (add-op "table.copy" :table-copy 3 0)
  (add-op "table.init" :table-init 3 0)
  (add-op "elem.drop" :elem 0 0)
  ;; memory
  (loop for (name align ty) in '(("i32.load" 4 :i32) ("i64.load" 8 :i64)
                                 ("f32.load" 4 :f32) ("f64.load" 8 :f64)
                                 ("i32.load8_s" 1 :i32) ("i32.load8_u" 1 :i32)
                                 ("i32.load16_s" 2 :i32) ("i32.load16_u" 2 :i32)
                                 ("i64.load8_s" 1 :i64) ("i64.load8_u" 1 :i64)
                                 ("i64.load16_s" 2 :i64) ("i64.load16_u" 2 :i64)
                                 ("i64.load32_s" 4 :i64) ("i64.load32_u" 4 :i64))
        do (add-op name :memarg 1 1 align `((:addr) (,ty))))
  (loop for (name align ty) in '(("i32.store" 4 :i32) ("i64.store" 8 :i64)
                                 ("f32.store" 4 :f32) ("f64.store" 8 :f64)
                                 ("i32.store8" 1 :i32) ("i32.store16" 2 :i32)
                                 ("i64.store8" 1 :i64) ("i64.store16" 2 :i64)
                                 ("i64.store32" 4 :i64))
        do (add-op name :memarg 2 0 align `((:addr ,ty) ())))
  (add-op "memory.size" :memory 0 1 nil '(() (:addr)))
  (add-op "memory.grow" :memory 1 1 nil '((:addr) (:addr)))
  (add-op "memory.fill" :memory 3 0 nil '((:addr :i32 :addr) ()))
  (add-op "memory.copy" :memory-copy 3 0 nil '((:addr :src-addr :copy-length) ()))
  (add-op "memory.init" :memory-init 3 0 nil '((:addr :i32 :i32) ()))
  (add-op "data.drop" :data 0 0 nil '(() ()))
  ;; constants
  (add-op "i32.const" :i32 0 1 nil '(() (:i32)))
  (add-op "i64.const" :i64 0 1 nil '(() (:i64)))
  (add-op "f32.const" :f32 0 1 nil '(() (:f32)))
  (add-op "f64.const" :f64 0 1 nil '(() (:f64)))
  ;; numeric
  (dolist (ty '(:i32 :i64))
    (let ((prefix (string-downcase (symbol-name ty))))
      (flet ((op (suffix pops sig)
               (add-op (concatenate 'string prefix "." suffix) :none pops 1 nil sig)))
        (op "eqz" 1 `((,ty) (:i32)))
        (dolist (suffix '("eq" "ne" "lt_s" "lt_u" "gt_s" "gt_u" "le_s" "le_u" "ge_s" "ge_u"))
          (op suffix 2 `((,ty ,ty) (:i32))))
        (dolist (suffix '("add" "sub" "mul" "div_s" "div_u" "rem_s" "rem_u" "and" "or" "xor"
                          "shl" "shr_s" "shr_u" "rotl" "rotr"))
          (op suffix 2 `((,ty ,ty) (,ty))))
        (dolist (suffix '("clz" "ctz" "popcnt" "extend8_s" "extend16_s"))
          (op suffix 1 `((,ty) (,ty)))))))
  (add-op "i64.extend32_s" :none 1 1 nil '((:i64) (:i64)))
  (dolist (ty '(:f32 :f64))
    (let ((prefix (string-downcase (symbol-name ty))))
      (flet ((op (suffix pops sig)
               (add-op (concatenate 'string prefix "." suffix) :none pops 1 nil sig)))
        (dolist (suffix '("eq" "ne" "lt" "gt" "le" "ge"))
          (op suffix 2 `((,ty ,ty) (:i32))))
        (dolist (suffix '("add" "sub" "mul" "div" "min" "max" "copysign"))
          (op suffix 2 `((,ty ,ty) (,ty))))
        (dolist (suffix '("abs" "neg" "ceil" "floor" "trunc" "nearest" "sqrt"))
          (op suffix 1 `((,ty) (,ty)))))))
  (loop for (name from to) in '(("i32.wrap_i64" :i64 :i32)
                                ("i64.extend_i32_s" :i32 :i64) ("i64.extend_i32_u" :i32 :i64)
                                ("f32.demote_f64" :f64 :f32) ("f64.promote_f32" :f32 :f64)
                                ("i32.reinterpret_f32" :f32 :i32)
                                ("i64.reinterpret_f64" :f64 :i64)
                                ("f32.reinterpret_i32" :i32 :f32)
                                ("f64.reinterpret_i64" :i64 :f64))
        do (add-op name :none 1 1 nil `((,from) (,to))))
  (dolist (to '(:i32 :i64))
    (dolist (from '(:f32 :f64))
      (dolist (sign '("s" "u"))
        (let ((sig `((,from) (,to))))
          (add-op (format nil "~(~A~).trunc_~(~A~)_~A" to from sign) :none 1 1 nil sig)
          (add-op (format nil "~(~A~).trunc_sat_~(~A~)_~A" to from sign) :none 1 1 nil sig)))))
  (dolist (to '(:f32 :f64))
    (dolist (from '(:i32 :i64))
      (dolist (sign '("s" "u"))
        (add-op (format nil "~(~A~).convert_~(~A~)_~A" to from sign) :none 1 1 nil
                `((,from) (,to))))))
  (hash-table-count *ops-by-name*))

(build-op-table)

;;; Other fixed keyword tables

(defparameter *val-types*
  '(("i32" . :i32) ("i64" . :i64) ("f32" . :f32) ("f64" . :f64)
    ("funcref" . :funcref) ("externref" . :externref) ("exnref" . :exnref)))

(defparameter *heap-types* '(("func" . :func) ("extern" . :extern) ("exn" . :exn)))

(defparameter *field-keywords*
  '("type" "import" "func" "table" "memory" "global" "tag" "export" "start" "elem" "data"))

(defparameter *section-names*
  '(("type" . :type) ("import" . :import) ("func" . :func) ("table" . :table)
    ("memory" . :memory) ("tag" . :tag) ("global" . :global) ("export" . :export)
    ("start" . :start) ("elem" . :elem) ("code" . :code) ("data" . :data)
    ("datacount" . :datacount)))

(defun lookup-keyword (text table)
  (cdr (assoc text table :test #'string=)))

(defun keyword-text (keyword table)
  (car (rassoc keyword table)))
