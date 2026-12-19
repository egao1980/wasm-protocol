(in-package #:wasm-protocol/snapshot-tests)

;;; Slice 6: the snapshot as a module: start, imports, names and comments, field
;;; order, validation, binary round trip, the instance left alone, load back.

(defparameter *bump-module*
  "(module $session
  ;; the counter
  (global $n (export `n`) (mut i32) (i32.const 0))
  (memory $mem (export `mem`) 1)
  ;; bump it
  (func $bump (export `bump`) (result i32)
    ;; add one
    (global.set $n (i32.add (global.get $n) (i32.const 1)))
    (i32.store (i32.const 16) (global.get $n))
    (global.get $n))
  (@custom `x` `ab`))"
  "The brief's example, with names, comments and a custom section.")

(defun bumped (&optional (times 1))
  (let ((instance (inst *bump-module*)))
    (loop repeat times do (invoke instance "bump" '()))
    instance))

(deftest snapshot-example
  (let ((instance (bumped)))
    (let ((snapshot (snapshot-instance instance)))
      (ok (equal '((:i32.const 1)) (init-form (first (module-globals snapshot)))))
      (ok (equal '((0 ((:i32.const 16)) (1))) (generated-datas snapshot)))
      (ok (equal '(2) (invoke (instantiate (engine) (read-wasm (write-wasm snapshot))) "bump" '()))
          "loaded back, the session goes on"))))

(deftest snapshot-keeps-names-comments-and-order
  (let* ((instance (bumped 3))
         (original (instance-module instance))
         (snapshot (snapshot-instance instance))
         (fields (module-fields snapshot))
         (count (length (module-fields original))))
    (ok (equal (module-name original) (module-name snapshot)) "module name kept")
    (ok (equal (mapcar #'type-of (module-fields original)) (mapcar #'type-of (subseq fields 0 count)))
        "original fields first, in their order")
    (ok (every (lambda (field) (and (typep field 'data-segment) (eq :active (data-mode field))))
               (subseq fields count))
        "then the generated segments")
    (loop for old in (module-fields original)
          for new in fields
          unless (typep old '(or global memory table data-segment element-segment))
            do (ok (wasm-equal old new) (format nil "~(~A~) unchanged" (type-of old))))
    (let ((old (first (module-globals original)))
          (new (first (module-globals snapshot))))
      (ok (equal "n" (global-name new)))
      (ok (wasm-equal (node-comments old) (node-comments new)) "a global keeps its comments"))
    (ok (equal "mem" (memory-name (first (module-memories snapshot)))))
    (let ((func (first (module-funcs snapshot))))
      (ok (equal "bump" (func-name func)))
      (ok (equal '(" bump it") (mapcar #'comment-text (node-comments func))))
      (ok (wasm-equal (func-body (first (module-funcs original))) (func-body func))
          "body with its comments"))
    (ok (equal '("x") (mapcar #'custom-name (module-customs snapshot))) "custom section kept")
    (ok (equal '("n" "mem" "bump") (mapcar #'export-name (module-exports snapshot))))))

(deftest snapshot-drops-start
  (let* ((instance (inst "(module (global $n (mut i32) (i32.const 0))
  (func $s (global.set $n (i32.const 9)))
  (start $s))"))
         (snapshot (snapshot-instance instance)))
    (ok (null (module-start snapshot)))
    (ok (notany (lambda (field) (typep field 'start)) (module-fields snapshot)))
    (ok (equal '((:i32.const 9)) (init-form (first (module-globals snapshot))))
        "its effects are in the state")
    (ok (equal '(global func) (mapcar #'type-of (module-fields snapshot))))))

(defun imports-instance ()
  (inst "(module
  (import `env` `h` (func $h))
  (import `env` `m` (memory 1))
  (import `env` `g` (global (mut i32)))
  (import `env` `t` (table 2 funcref))
  (global (mut i32) (i32.const 0)))"
        :imports `(("env" . (("h" . ,(host '() '() (lambda () '())))
                             ("m" . ,(make-instance 'counted-memory))
                             ("g" . ,(make-instance 'counted-global))
                             ("t" . ,(make-instance 'counted-table)))))))

(deftest snapshot-keeps-imports-unread
  (let* ((instance (imports-instance))
         (*reads* 0)
         (snapshot (snapshot-instance instance)))
    (ok (= 0 *reads*) "imported memory, global and table are not read")
    (ok (= 4 (length (module-imports snapshot))))
    (ok (every #'wasm-equal (module-imports (instance-module instance)) (module-imports snapshot))
        "imports kept")
    (ok (null (generated-datas snapshot)) "no contents for an imported memory")
    (ok (null (generated-elems snapshot)) "no contents for an imported table")
    (ok (null (module-memories snapshot)))
    (ok (null (module-tables snapshot)))))

(deftest snapshot-leaves-the-instance-alone
  (let* ((instance (table-instance))
         (module (instance-module instance))
         (text (write-wat module))
         (snapshot (snapshot-instance instance)))
    (ok (not (eq module snapshot)))
    (ok (eq module (instance-module instance)))
    (ok (equal text (write-wat (instance-module instance))) "the instance's module is not modified")
    (ok (equal (write-wat snapshot) (write-wat (snapshot-instance instance)))
        "a second snapshot of the idle instance is the same")))

(deftest snapshot-validates
  (dolist (instance (list (bumped 2) (table-instance) (changed-globals-instance)
                          (inst *data-module*) (imports-instance)))
    (let ((snapshot (snapshot-instance instance)))
      (ok (eq snapshot (validate-module snapshot)) "validate-module passes"))))

(deftest snapshot-binary-round-trip
  (dolist (instance (list (bumped 2) (table-instance) (changed-globals-instance)
                          (inst *data-module*)))
    (let* ((octets (write-wasm (snapshot-instance instance)))
           (back (read-wasm octets)))
      (ok (typep back 'wasm-module))
      (ok (equalp octets (write-wasm back)) "read-wasm then write-wasm gives the same octets")))
  (let ((back (read-wasm (write-wasm (snapshot-instance (bumped))))))
    (ok (equal "bump" (func-name (first (module-funcs back)))) "names travel")
    (ok (equal '(" bump it") (mapcar #'comment-text (node-comments (first (module-funcs back)))))
        "comments travel")))

(defun global-state (instance)
  (loop for k from 0
        for global = (instance-extern instance :global k)
        while global
        collect (let ((value (global-value global)))
                  (if (typep value 'function-extern) (list :func (func-position instance value)) value))))

(defun table-state (instance)
  (loop for k from 0
        for table = (instance-extern instance :table k)
        while table
        collect (loop for e below (table-size table)
                      collect (func-position instance (table-ref table e)))))

(defun same-state-p (a b)
  (and (= (length a) (length b))
       (every (lambda (x y) (if (consp x) (equal x y) (wasm-value-equal x y))) a b)))

(deftest snapshot-loads-back
  (let* ((instance (bumped 5))
         (loaded (instantiate (engine) (read-wasm (write-wasm (snapshot-instance instance))))))
    (ok (same-state-p (global-state instance) (global-state loaded)) "same globals")
    (ok (equalp (memory-read (instance-extern instance :memory 0) 0 65536)
                (memory-read (instance-extern loaded :memory 0) 0 65536))
        "same memory octets"))
  (let* ((instance (table-instance))
         (loaded (instantiate (engine) (snapshot-instance instance))))
    (ok (equal '((0 1 :null 2 0 :null) (:null :null :null) (:null 1)) (table-state instance)))
    (ok (equal (table-state instance) (table-state loaded)) "same table entries"))
  (let* ((host (host '() '() (lambda () '())))
         (provider (inst "(module (global (export `c`) i32 (i32.const 11)))"))
         (imports `(("env" . (("h" . ,host) ("g" . ,(make-instance 'counted-global))))
                    ("p" . ,provider)))
         (instance (inst *globals-module* :imports imports)))
    (setf (global-value (instance-extern instance :global 2)) -5)
    (setf (global-value (instance-extern instance :global 4)) (make-wasm-float :f32 #x7fa00001))
    (setf (global-value (instance-extern instance :global 6)) (instance-extern instance :func 1))
    (setf (global-value (instance-extern instance :global 7)) host)
    (let ((loaded (instantiate (engine) (read-wasm (write-wasm (snapshot-instance instance)))
                               :imports imports)))
      (ok (same-state-p (global-state instance) (global-state loaded))
          "same globals: numbers, NaN payloads by bits, functions by index"))))
