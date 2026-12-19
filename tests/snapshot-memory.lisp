(in-package #:wasm-protocol/snapshot-tests)

;;; Slice 6: memory and table limits, memory contents as generated data
;;; segments, original data segments made passive.

(defun limits-pair (limits)
  (list (limits-min limits) (limits-max limits)))

(deftest snapshot-limits
  (let ((instance (inst "(module (memory 1 5) (table 2 10 funcref) (table 1 externref))")))
    (ok (= 1 (memory-grow (instance-extern instance :memory 0) 2)))
    (ok (= 2 (table-grow (instance-extern instance :table 0) 3)))
    (let ((snapshot (snapshot-instance instance)))
      (ok (equal '(3 5) (limits-pair (memory-limits (first (module-memories snapshot)))))
          "memory: min = memory-size now, max kept")
      (ok (equal '(5 10) (limits-pair (table-limits (first (module-tables snapshot)))))
          "table: min = table-size now, max kept")
      (ok (equal '(1 nil) (limits-pair (table-limits (second (module-tables snapshot)))))
          "no max stays none")))
  (let ((instance (inst "(module (memory 2))")))
    (ok (equal '(2 nil) (limits-pair (memory-limits (first (module-memories (snapshot-instance instance)))))))))

(defun memory-snapshot (writes &key (pages 1))
  "The generated data segments of a snapshot of a PAGES-page memory after WRITES,
a list of (address . octets)."
  (let ((instance (inst (format nil "(module (memory ~D))" pages))))
    (loop for (address . octets) in writes
          do (apply #'write-octets instance address octets))
    (generated-datas (snapshot-instance instance))))

(deftest snapshot-memory-contents
  (ok (null (memory-snapshot '())) "a memory of zeros gives no segment")
  (ok (null (memory-snapshot '((100 0 0 0)))) "zeros written are zeros")
  (ok (equal '((0 ((:i32.const 16)) (1))) (memory-snapshot '((16 1)))))
  (ok (equal '((0 ((:i32.const 301)) (5 0 6))) (memory-snapshot '((300 0 5 0 6 0))))
      "a stretch starts and ends with a non-zero octet")
  (ok (equal '((0 ((:i32.const 100)) (1 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 2)))
             (memory-snapshot '((100 1) (116 2))))
      "15 zero octets stay inside a segment")
  (ok (equal '((0 ((:i32.const 200)) (1)) (0 ((:i32.const 217)) (2)))
             (memory-snapshot '((200 1) (217 2))))
      "16 zero octets end a segment")
  (ok (equal '((0 ((:i32.const 0)) (9)) (0 ((:i32.const 65534)) (7 8)))
             (memory-snapshot '((65534 7 8) (0 9))))
      "a run at the end of memory; segments in address order")
  (ok (equal '((0 ((:i32.const 70000)) (3)))
             (memory-snapshot '((70000 3)) :pages 2))
      "past the first page"))

(deftest snapshot-high-addresses-are-negative
  (let* ((instance (sparse-instance 32769))
         (memory (instance-extern instance :memory 0)))
    (memory-write memory 5 (coerce '(1) '(simple-array (unsigned-byte 8) (*))))
    (memory-write memory (expt 2 31) (coerce '(2 3) '(simple-array (unsigned-byte 8) (*))))
    (memory-write memory (+ (expt 2 31) 65535) (coerce '(4) '(simple-array (unsigned-byte 8) (*))))
    (ok (equal '((0 ((:i32.const 5)) (1))
                 (0 ((:i32.const -2147483648)) (2 3))
                 (0 ((:i32.const -2147418113)) (4)))
               (generated-datas (snapshot-instance instance)))
        "addresses at or above 2^31 as signed 32-bit offsets")))

(defparameter *data-module*
  "(module (memory 1)
  (data $a (i32.const 16) `\\01\\02`)
  (data $p `ab`)
  (data $q `cd`))")

(defun data-summary (data)
  (list (data-name data) (data-mode data) (data-memory data) (data-offset data)
        (coerce (data-bytes data) 'list)))

(deftest snapshot-data-segment-modes
  (let* ((instance (inst *data-module*))
         (snapshot (snapshot-instance instance))
         (datas (module-datas snapshot)))
    (ok (equal '(("a" :passive nil nil ()) ("p" :passive nil nil (97 98)) ("q" :passive nil nil (99 100)))
               (mapcar #'data-summary (subseq datas 0 3)))
        "applied active segment: empty passive; passive ones keep their bytes")
    (ok (equal '((0 ((:i32.const 16)) (1 2))) (generated-datas snapshot))
        "the applied bytes are in the memory contents"))
  (let ((instance (inst *data-module*)))
    (setf (dropped-segments instance) '((:data 2)))
    (ok (equal '(("a" :passive nil nil (1 2)) ("p" :passive nil nil (97 98)) ("q" :passive nil nil ()))
               (mapcar #'data-summary (subseq (module-datas (snapshot-instance instance)) 0 3)))
        "segment-dropped-p decides: dropped is empty, not dropped keeps its bytes")))
