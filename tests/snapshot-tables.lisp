(in-package #:wasm-protocol/snapshot-tests)

;;; Slice 6: table contents as generated element segments, original element
;;; segments by dropped state.

(defparameter *table-module*
  "(module
  (func $a) (func $b) (func $c)
  (table $t 6 funcref)
  (table $x 3 externref)
  (table $u 2 funcref)
  (elem $e0 (i32.const 0) func $a $b)
  (elem $e1 func $c)
  (elem $e2 declare func $a))")

(defun ref-func (index name)
  `((:ref.func (:idx ,index ,name))))

(defun table-instance ()
  (let ((instance (inst *table-module*)))
    (setf (table-ref (instance-extern instance :table 0) 3) (instance-extern instance :func 2))
    (setf (table-ref (instance-extern instance :table 0) 4) (instance-extern instance :func 0))
    (setf (table-ref (instance-extern instance :table 2) 1) (instance-extern instance :func 1))
    instance))

(deftest snapshot-table-contents
  (let* ((snapshot (snapshot-instance (table-instance)))
         (generated (remove-if-not (lambda (elem) (eq :active (elem-mode elem)))
                                   (module-elems snapshot))))
    (ok (equal `((0 ((:i32.const 0)) (,(ref-func 0 "a") ,(ref-func 1 "b")))
                 (0 ((:i32.const 3)) (,(ref-func 2 "c") ,(ref-func 0 "a")))
                 (2 ((:i32.const 1)) (,(ref-func 1 "b"))))
               (generated-elems snapshot))
        "one segment per run of non-null elements, tables in index order; nulls skipped")
    (ok (every (lambda (elem) (wasm-equal (make-val-type :funcref) (elem-ref-type elem))) generated)
        "the table's ref type")
    (ok (every (lambda (elem) (and (null (elem-name elem)) (null (node-comments elem)))) generated)
        "no names, no comments"))
  (let ((instance (table-instance)))
    (setf (table-ref (instance-extern instance :table 0) 5) (instance-extern instance :func 1))
    (setf (table-ref (instance-extern instance :table 0) 0) :null)
    (ok (equal `((0 ((:i32.const 1)) (,(ref-func 1 "b")))
                 (0 ((:i32.const 3)) (,(ref-func 2 "c") ,(ref-func 0 "a") ,(ref-func 1 "b")))
                 (2 ((:i32.const 1)) (,(ref-func 1 "b"))))
               (generated-elems (snapshot-instance instance)))
        "a run at the end of the table; a null at the start"))
  (ok (null (generated-elems (snapshot-instance (inst "(module (table 4 funcref) (table 2 externref))"))))
      "null tables give no segment"))

(defun elem-summary (elem)
  (list (elem-name elem) (elem-mode elem) (elem-table elem) (elem-offset elem)
        (mapcar #'expr-form (elem-items elem))))

(deftest snapshot-element-segment-modes
  (let ((elems (module-elems (snapshot-instance (table-instance)))))
    (ok (equal `(("e0" :declarative nil nil (,(ref-func 0 "a") ,(ref-func 1 "b")))
                 ("e1" :passive nil nil (,(ref-func 2 "c")))
                 ("e2" :declarative nil nil (,(ref-func 0 "a"))))
               (mapcar #'elem-summary (subseq elems 0 3)))
        "dropped (applied, declarative): declarative; not dropped: passive; items kept"))
  (let ((instance (table-instance)))
    (setf (dropped-segments instance) '((:elem 1)))
    (ok (equal `(("e0" :passive nil nil (,(ref-func 0 "a") ,(ref-func 1 "b")))
                 ("e1" :declarative nil nil (,(ref-func 2 "c")))
                 ("e2" :passive nil nil (,(ref-func 0 "a"))))
               (mapcar #'elem-summary (subseq (module-elems (snapshot-instance instance)) 0 3)))
        "segment-dropped-p decides")))
