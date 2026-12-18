(in-package #:wasm-protocol)

;;; One fixed table of instructions. The reader looks mnemonics up as strings;
;;; keywords are made once, here, from the literal names in this file.

(defstruct (op-info (:constructor make-op-info (name keyword imm pops pushes align)))
  "NAME the spec mnemonic, KEYWORD the instruction-op, IMM the immediate kind,
POPS / PUSHES the stack shape used by the folded printer (NIL: unknown or
not foldable), ALIGN the natural alignment of loads and stores in bytes."
  name keyword imm pops pushes align)

(defvar *ops-by-name* (make-hash-table :test 'equal))
(defvar *ops-by-keyword* (make-hash-table :test 'eq))

(defun add-op (name imm pops pushes &optional align)
  (let ((info (make-op-info name (intern (string-upcase name) :keyword)
                            imm pops pushes align)))
    (setf (gethash name *ops-by-name*) info
          (gethash (op-info-keyword info) *ops-by-keyword*) info)))

(defun find-op (name)
  "The op-info for mnemonic NAME, or NIL."
  (gethash name *ops-by-name*))

(defun op-info-of (keyword)
  (gethash keyword *ops-by-keyword*))

(defun op-name (keyword)
  (let ((info (op-info-of keyword)))
    (if info (op-info-name info) (string-downcase (symbol-name keyword)))))

(defun build-op-table ()
  (clrhash *ops-by-name*)
  (clrhash *ops-by-keyword*)
  ;; control
  (add-op "unreachable" :none nil nil)
  (add-op "nop" :none 0 0)
  (add-op "block" :block nil nil)
  (add-op "loop" :loop nil nil)
  (add-op "if" :if 1 nil)
  (add-op "br" :label nil nil)
  (add-op "br_if" :label 1 nil)
  (add-op "br_table" :br-table 1 nil)
  (add-op "return" :none nil nil)
  (add-op "call" :func nil nil)
  (add-op "call_indirect" :call-indirect nil nil)
  ;; references
  (add-op "ref.null" :heap-type 0 1)
  (add-op "ref.is_null" :none 1 1)
  (add-op "ref.func" :func 0 1)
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
  (loop for (name align) in '(("i32.load" 4) ("i64.load" 8) ("f32.load" 4) ("f64.load" 8)
                              ("i32.load8_s" 1) ("i32.load8_u" 1)
                              ("i32.load16_s" 2) ("i32.load16_u" 2)
                              ("i64.load8_s" 1) ("i64.load8_u" 1)
                              ("i64.load16_s" 2) ("i64.load16_u" 2)
                              ("i64.load32_s" 4) ("i64.load32_u" 4))
        do (add-op name :memarg 1 1 align))
  (loop for (name align) in '(("i32.store" 4) ("i64.store" 8) ("f32.store" 4) ("f64.store" 8)
                              ("i32.store8" 1) ("i32.store16" 2)
                              ("i64.store8" 1) ("i64.store16" 2) ("i64.store32" 4))
        do (add-op name :memarg 2 0 align))
  (add-op "memory.size" :memory 0 1)
  (add-op "memory.grow" :memory 1 1)
  (add-op "memory.fill" :memory 3 0)
  (add-op "memory.copy" :memory-copy 3 0)
  (add-op "memory.init" :memory-init 3 0)
  (add-op "data.drop" :data 0 0)
  ;; constants
  (add-op "i32.const" :i32 0 1)
  (add-op "i64.const" :i64 0 1)
  (add-op "f32.const" :f32 0 1)
  (add-op "f64.const" :f64 0 1)
  ;; numeric
  (dolist (ty '("i32" "i64"))
    (add-op (concatenate 'string ty ".eqz") :none 1 1)
    (dolist (op '("eq" "ne" "lt_s" "lt_u" "gt_s" "gt_u" "le_s" "le_u" "ge_s" "ge_u"
                  "add" "sub" "mul" "div_s" "div_u" "rem_s" "rem_u" "and" "or" "xor"
                  "shl" "shr_s" "shr_u" "rotl" "rotr"))
      (add-op (concatenate 'string ty "." op) :none 2 1))
    (dolist (op '("clz" "ctz" "popcnt" "extend8_s" "extend16_s"))
      (add-op (concatenate 'string ty "." op) :none 1 1)))
  (add-op "i64.extend32_s" :none 1 1)
  (dolist (ty '("f32" "f64"))
    (dolist (op '("eq" "ne" "lt" "gt" "le" "ge" "add" "sub" "mul" "div" "min" "max"
                  "copysign"))
      (add-op (concatenate 'string ty "." op) :none 2 1))
    (dolist (op '("abs" "neg" "ceil" "floor" "trunc" "nearest" "sqrt"))
      (add-op (concatenate 'string ty "." op) :none 1 1)))
  (dolist (name '("i32.wrap_i64" "i64.extend_i32_s" "i64.extend_i32_u"
                  "f32.demote_f64" "f64.promote_f32"
                  "i32.reinterpret_f32" "i64.reinterpret_f64"
                  "f32.reinterpret_i32" "f64.reinterpret_i64"))
    (add-op name :none 1 1))
  (dolist (to '("i32" "i64"))
    (dolist (from '("f32" "f64"))
      (dolist (sign '("s" "u"))
        (add-op (format nil "~A.trunc_~A_~A" to from sign) :none 1 1)
        (add-op (format nil "~A.trunc_sat_~A_~A" to from sign) :none 1 1))))
  (dolist (to '("f32" "f64"))
    (dolist (from '("i32" "i64"))
      (dolist (sign '("s" "u"))
        (add-op (format nil "~A.convert_~A_~A" to from sign) :none 1 1))))
  (hash-table-count *ops-by-name*))

(build-op-table)

;;; Other fixed keyword tables

(defparameter *val-types*
  '(("i32" . :i32) ("i64" . :i64) ("f32" . :f32) ("f64" . :f64)
    ("funcref" . :funcref) ("externref" . :externref)))

(defparameter *heap-types* '(("func" . :func) ("extern" . :extern)))

(defparameter *field-keywords*
  '("type" "import" "func" "table" "memory" "global" "export" "start" "elem" "data"))

(defparameter *section-names*
  '(("type" . :type) ("import" . :import) ("func" . :func) ("table" . :table)
    ("memory" . :memory) ("global" . :global) ("export" . :export)
    ("start" . :start) ("elem" . :elem) ("code" . :code) ("data" . :data)
    ("datacount" . :datacount)))

(defun lookup-keyword (text table)
  (cdr (assoc text table :test #'string=)))

(defun keyword-text (keyword table)
  (car (rassoc keyword table)))
