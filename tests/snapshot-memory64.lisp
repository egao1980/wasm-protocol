(in-package #:wasm-protocol/snapshot-tests)

;;; WebAssembly 3.0 slice 1 (wasm-protocol#30): snapshots of instances with
;;; several memories, one of them 64-bit.

(defun octet-vector (&rest octets)
  (coerce octets '(vector (unsigned-byte 8))))

(deftest snapshot-two-memories-one-i64
  (let ((instance (inst "(module (memory $a 1) (memory $b i64 1 2))")))
    (memory-write (instance-extern instance :memory 0) 16 (octet-vector 1))
    (memory-write (instance-extern instance :memory 1) 32 (octet-vector 2 3))
    (let ((snapshot (snapshot-instance instance)))
      (ok (equal '((0 ((:i32.const 16)) (1)) (1 ((:i64.const 32)) (2 3)))
                 (generated-datas snapshot))
          "one segment per memory; i64 offset for the i64 memory")
      (ok (eq :i64 (limits-address-type (memory-limits (second (module-memories snapshot))))))
      (ok (equal '(1 2) (let ((l (memory-limits (second (module-memories snapshot)))))
                          (list (limits-min l) (limits-max l)))))
      (ok (null (caught (validate-module snapshot))) "the snapshot validates")
      (ok (wasm-equal (read-wasm (write-wasm snapshot)) (module-binary-form snapshot))
          "and round-trips through the binary format"))))
