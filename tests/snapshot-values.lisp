(in-package #:wasm-protocol/snapshot-tests)

;;; Slice 6: values with no constant form, wasm-snapshot-value-error and use-null.

(defparameter *values-module*
  "(module
  (func $f)
  (global $n i32 (i32.const 0))
  (global $x (mut externref) (ref.null extern))
  (global $y (mut funcref) (ref.null func))
  (global $z (mut funcref) (ref.null func))
  (table $t 2 funcref)
  (table $u 4 externref))")

(defvar *host-a* (list :host-a))
(defvar *host-b* (list :host-b))
(defvar *host-c* (list :host-c))

(defun values-instance ()
  "Values with no constant form at global 1 (externref), global 2 (a function of
another instance), global 3 (a host function that is not an import), table 0
element 1, table 1 elements 0 and 3."
  (let* ((instance (inst *values-module*))
         (other (inst "(module (func $o (export `o`)))"))
         (foreign (instance-export other "o"))
         (stray (host '() '() (lambda () '()))))
    (setf (global-value (instance-extern instance :global 1)) *host-a*)
    (setf (global-value (instance-extern instance :global 2)) foreign)
    (setf (global-value (instance-extern instance :global 3)) stray)
    (setf (table-ref (instance-extern instance :table 0) 0) (instance-extern instance :func 0))
    (setf (table-ref (instance-extern instance :table 0) 1) foreign)
    (setf (table-ref (instance-extern instance :table 1) 0) *host-b*)
    (setf (table-ref (instance-extern instance :table 1) 3) *host-c*)
    (values instance foreign stray)))

(deftest snapshot-value-error-unhandled
  (let* ((instance (values-instance))
         (result :none)
         (c (caught (setf result (snapshot-instance instance)))))
    (ok (typep c 'wasm-snapshot-value-error))
    (ok (typep c 'wasm-snapshot-error))
    (ok (eq :none result) "the error unwinds; nothing is returned")
    (when (typep c 'wasm-snapshot-value-error)
      (ok (eq instance (wasm-snapshot-error-instance c)))
      (ok (eq (instance-extern instance :global 1) (wasm-snapshot-value-error-extern c))
          "the first one: global 1")
      (ok (null (wasm-snapshot-value-error-index c)) "NIL for a global")
      (ok (eq *host-a* (wasm-snapshot-value-error-value c)))
      (ok (starts-with "no constant form for a value: global 1" (princ-to-string c)))
      (ok (starts-with "no constant form for a value" (wasm-snapshot-error-message c)))))
  (let* ((instance (values-instance))
         (c (caught (handler-bind ((wasm-snapshot-value-error (lambda (c) (declare (ignore c)) nil)))
                      (snapshot-instance instance)))))
    (ok (typep c 'wasm-snapshot-value-error) "a handler that declines: still an error")))

(deftest snapshot-value-errors-in-order
  (multiple-value-bind (instance foreign stray) (values-instance)
    (let* ((seen '())
           (snapshot (handler-bind ((wasm-snapshot-value-error
                                      (lambda (c)
                                        (push (list (wasm-snapshot-value-error-extern c)
                                                    (wasm-snapshot-value-error-index c)
                                                    (wasm-snapshot-value-error-value c)
                                                    (princ-to-string c)
                                                    (and (find-restart 'use-null c) t))
                                              seen)
                                        (use-null c))))
                       (snapshot-instance instance)))
           (seen (reverse seen)))
      (ok (equal (list (list (instance-extern instance :global 1) nil *host-a*)
                       (list (instance-extern instance :global 2) nil foreign)
                       (list (instance-extern instance :global 3) nil stray)
                       (list (instance-extern instance :table 0) 1 foreign)
                       (list (instance-extern instance :table 1) 0 *host-b*)
                       (list (instance-extern instance :table 1) 3 *host-c*))
                 (mapcar (lambda (entry) (subseq entry 0 3)) seen))
          "mutable globals by index, then tables by index, elements by index")
      (ok (every (lambda (entry) (fifth entry)) seen) "each offers use-null")
      (ok (every #'starts-with
                 '("no constant form for a value: global 1"
                   "no constant form for a value: global 2"
                   "no constant form for a value: global 3"
                   "no constant form for a value: table 0 element 1"
                   "no constant form for a value: table 1 element 0"
                   "no constant form for a value: table 1 element 3")
                 (mapcar #'fourth seen))
          "the reports")
      (ok (typep snapshot 'wasm-module) "use-null: the snapshot goes on")
      (let ((globals (module-globals snapshot)))
        (ok (equal '((:i32.const 0)) (init-form (nth 0 globals))))
        (ok (equal '((:ref.null :extern)) (init-form (nth 1 globals))) "ref.null of the global's type")
        (ok (equal '((:ref.null :func)) (init-form (nth 2 globals))))
        (ok (equal '((:ref.null :func)) (init-form (nth 3 globals)))))
      (ok (equal `((0 ((:i32.const 0)) (,(ref-func 0 "f")))) (generated-elems snapshot))
          "table elements: skipped, as null")
      (ok (eq snapshot (validate-module snapshot))))))

(deftest use-null-as-a-function
  (let* ((instance (values-instance))
         (snapshot (handler-bind ((wasm-snapshot-value-error
                                    (lambda (c) (declare (ignore c)) (use-null))))
                     (snapshot-instance instance))))
    (ok (typep snapshot 'wasm-module) "(use-null) with no condition finds the restart")
    (ok (equal '((:ref.null :extern)) (init-form (second (module-globals snapshot))))))
  (let* ((instance (values-instance))
         (snapshot (handler-bind ((wasm-snapshot-value-error
                                    (lambda (c) (declare (ignore c)) (invoke-restart 'use-null))))
                     (snapshot-instance instance))))
    (ok (typep snapshot 'wasm-module) "the restart is named use-null")))
