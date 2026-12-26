(in-package #:wasm-protocol/snapshot-tests)

;;; wasm-protocol#53: VALUE-CONSTANT, a wasm value as constant instructions, or
;;; NIL when it has none. GC objects are a test engine's structs: BOX and ROW.

(defstruct (box (:include gc-struct) (:constructor make-box (def fields)))
  def fields)

(defmethod gc-struct-type ((s box)) (box-def s))
(defmethod gc-struct-field ((s box) index) (svref (box-fields s) index))
(defmethod (setf gc-struct-field) (value (s box) index)
  (setf (svref (box-fields s) index) value))

(defstruct (row (:include gc-array) (:constructor make-row (def elements)))
  def elements)

(defmethod gc-array-type ((a row)) (row-def a))
(defmethod gc-array-length ((a row)) (length (row-elements a)))
(defmethod gc-array-element ((a row) index) (svref (row-elements a) index))
(defmethod (setf gc-array-element) (value (a row) index)
  (setf (svref (row-elements a) index) value))

(defparameter *gc-module*
  "(module
  (type $pair (struct (field i32) (field i32)))
  (type $node (struct (field $v i32) (field $next (mut (ref null $node)))))
  (type $bytes (array (mut i8)))
  (type $refs (array (mut anyref)))
  (func $f)
  (func $g (result i32) (i32.const 1)))")

(defun gc-def (instance n)
  (nth n (module-types (instance-module instance))))

(defun vt (designator)
  (make-val-type designator))

(defun ref-to (instance n &key (nullable t))
  (make-instance 'ref-type :nullable nullable
                           :heap-type (make-idx n :name (type-def-name (gc-def instance n)))))

(defun heap-ref (heap)
  (make-instance 'ref-type :nullable t :heap-type heap))

(defun vc (value type instance)
  "VALUE-CONSTANT as instruction forms, or NIL."
  (let ((insns (value-constant value type instance)))
    (and insns (expr-form insns))))

(deftest value-constant-numbers
  (let ((i (inst *gc-module*)))
    (ok (equal '((:i32.const -1)) (vc #xFFFFFFFF (vt :i32) i)) "i32 signed")
    (ok (equal '((:i64.const -2)) (vc -2 (vt :i64) i)))
    (ok (equal '((:f32.const #x7FC00001)) (vc (make-wasm-float :f32 #x7FC00001) (vt :f32) i))
        "f32 bits, NaN payload kept")
    (ok (equal '((:f64.const #x3FF0000000000000))
               (vc (make-wasm-float :f64 #x3FF0000000000000) (vt :f64) i)))
    (ok (equal '((:v128.const 5)) (vc 5 (vt :v128) i)) "v128 bits")))

(deftest value-constant-references
  (let* ((i (inst *gc-module*))
         (other (inst "(module (func $o (export `o`)))"))
         (g (instance-extern i :func 1)))
    (ok (equal '((:ref.null :func)) (vc :null (vt :funcref) i)))
    (ok (equal '((:ref.null :extern)) (vc :null (vt :externref) i)))
    (ok (equal '((:ref.null :exn)) (vc :null (vt :exnref) i)))
    (ok (equal '((:ref.func (:idx 1 "g"))) (vc g (vt :funcref) i)) "a function of INSTANCE, by name")
    (ok (null (value-constant (instance-export other "o") (vt :funcref) i))
        "a function of another instance: none")
    (ok (null (value-constant (list :host) (vt :externref) i)) "a host externref: none")
    (ok (null (value-constant (list :host) (heap-ref :any) i))
        "a host object as anyref: none")
    (let* ((tag (make-host-tag (list (vt :i32))))
           (exn (make-exception-object tag (list 1))))
      (ok (null (value-constant exn (vt :exnref) i)) "an exception: none"))))

(deftest value-constant-gc-trees
  (let* ((i (inst *gc-module*))
         (pair (make-box (gc-def i 0) (vector 1 2)))
         (tail (make-box (gc-def i 1) (vector 2 :null)))
         (list2 (make-box (gc-def i 1) (vector 1 tail)))
         (bytes (make-row (gc-def i 2) (vector 255 1)))
         (refs (make-row (gc-def i 3) (vector (make-i31 -3) pair :null))))
    (ok (equal '((:i32.const -3) (:ref.i31)) (vc (make-i31 -3) (heap-ref :i31) i)) "i31")
    (ok (equal '((:i32.const 1) (:i32.const 2) (:struct.new (:idx 0 "pair")))
               (vc pair (ref-to i 0) i))
        "struct.new over the fields")
    (ok (equal '((:i32.const 1) (:i32.const 2) (:ref.null (:idx 1 "node"))
                 (:struct.new (:idx 1 "node")) (:struct.new (:idx 1 "node")))
               (vc list2 (ref-to i 1) i))
        "a tree of structs, null fields as ref.null")
    (ok (equal '((:i32.const 255) (:i32.const 1) (:array.new_fixed (:idx 2 "bytes") 2))
               (vc bytes (ref-to i 2) i))
        "packed elements as their stored bits")
    (ok (equal '((:i32.const -3) (:ref.i31) (:i32.const 1) (:i32.const 2)
                 (:struct.new (:idx 0 "pair")) (:ref.null :any)
                 (:array.new_fixed (:idx 3 "refs") 3))
               (vc refs (ref-to i 3) i)))
    (ok (equal '((:i32.const 1) (:i32.const 2) (:struct.new (:idx 0 "pair")) (:extern.convert_any))
               (vc pair (vt :externref) i))
        "a GC object as externref: extern.convert_any")
    (ok (equal (vc pair (ref-to i 0) i) (vc pair (ref-to i 0) i))
        "each call starts afresh: the same object twice in two calls")))

(deftest value-constant-shared-and-cyclic
  (let* ((i (inst *gc-module*))
         (pair (make-box (gc-def i 0) (vector 1 2)))
         (shared (make-row (gc-def i 3) (vector pair pair)))
         (loop-node (make-box (gc-def i 1) (vector 1 :null))))
    (setf (gc-struct-field loop-node 1) loop-node)
    (ok (null (value-constant shared (ref-to i 3) i)) "an object reached twice: none")
    (ok (null (value-constant loop-node (ref-to i 1) i)) "a cycle: none")
    (ok (value-constant (make-row (gc-def i 3) (vector (make-i31 1) (make-i31 1))) (ref-to i 3) i)
        "i31 values are not objects: twice is fine")))

(deftest value-constant-foreign-struct
  (let* ((i (inst *gc-module*))
         (other (module-of "(module (type $q (struct (field f32))))"))
         (q (make-box (first (module-types other)) (vector (make-wasm-float :f32 0)))))
    (ok (null (value-constant q (heap-ref :struct) i))
        "a struct whose type INSTANCE's module lacks: none")))

(deftest value-constant-reads-back
  (let* ((i (inst *gc-module*))
         (tail (make-box (gc-def i 1) (vector 2 :null)))
         (list2 (make-box (gc-def i 1) (vector 1 tail)))
         (text (write-wat (value-constant list2 (ref-to i 1) i) :module (instance-module i))))
    (ok (equal (format nil "(struct.new $node~%  (i32.const 1)~%  (struct.new $node~%    (i32.const 2)~%    (ref.null $node)~%  )~%)~%")
               text)
        "folded with :module")
    (ok (equal '(:i32.const :i32.const :ref.null :struct.new :struct.new)
               (mapcar #'instruction-op (read-wat-input text :module (instance-module i))))
        "and reads back")))

(defun merged-with-global (instance insns global-text)
  "INSTANCE's module plus the global of GLOBAL-TEXT, its init made INSNS."
  (let* ((module (instance-module instance))
         (global (first (read-wat-input global-text :module module))))
    (make-instance 'wasm-module
                   :fields (append (module-fields module)
                                   (list (make-instance 'global
                                                        :mutable t
                                                        :val-type (global-val-type global)
                                                        :init insns))))))

(deftest value-constant-deep-and-wide
  ;; no control stack per nested object, no argument per element (#70)
  (let* ((i (inst *gc-module*))
         (depth 100000)
         (width 1000000)
         (chain :null))
    (dotimes (v depth) (setf chain (make-box (gc-def i 1) (vector v chain))))
    (let ((insns (value-constant chain (ref-to i 1) i)))
      (ok (= (+ depth 1 depth) (length insns)) "a list of 100,000 structs")
      (ok (equal (list (1- depth) (- depth 2))
                 (mapcar (lambda (insn) (first (instruction-args insn))) (subseq insns 0 2)))
          "outermost value first")
      (ok (validate-module
           (read-wasm (write-wasm (merged-with-global i insns "(global (mut (ref null $node)) (ref.null $node))"))))
          "reads back and validates"))
    (let ((insns (value-constant (make-row (gc-def i 2) (make-array width :initial-element 7))
                                 (ref-to i 2) i)))
      (ok (= (1+ width) (length insns)) "an array of 1,000,000 bytes")
      (ok (validate-module
           (read-wasm (write-wasm (merged-with-global i insns "(global (mut (ref null $bytes)) (ref.null $bytes))"))))
          "reads back and validates"))))
