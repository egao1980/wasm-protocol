(in-package #:wasm-protocol/debug-tests)

;;; Slice 5: the protocol's side of "fix and continue". A test stands in for
;;; the engine: it signals the trap with the stub call's frames in place and
;;; establishes the restarts with the condition.

(defparameter *new-avg*
  "(func $avg (param $sum i32) (param $n i32) (result i32)
     (if (result i32) (i32.eqz (local.get $n)) (then (i32.const 0))
       (else (i32.div_s (local.get $sum) (local.get $n)))))")

(defun run-avg (frame)
  "What an engine does at the trap: signal it, the restarts with it."
  (restart-case (error 'wasm-integer-divide-by-zero
                       :call (frame-call frame)
                       :instance (frame-instance frame)
                       :field (frame-func frame)
                       :instruction (frame-instruction frame)
                       :path (frame-path frame))
    (retry-instruction () :retried)
    (use-value (values) (list :used values))
    (restart-frame (f) (list :restarted f))
    (return-from-frame (f values) (list :returned f values))))

(deftest debug-fix-and-continue
  (let* ((frame (stop-frame *avg* :at 2 :locals '(10 0) :operands '(10 0)))
         (instance (frame-instance frame))
         (old-avg (frame-func frame))
         (seen '()))
    (ok (equal (list :restarted frame)
               (handler-bind ((wasm-trap
                                (lambda (c)
                                  (let ((f (first (call-frames (wasm-stop-call c)))))
                                    (push (frame-description f) seen)
                                    (push (frame-locals f) seen)
                                    (push (frame-operands f) seen)
                                    (push (eval-in-frame f "(local.get $sum)") seen)
                                    (push (redefine-fields (frame-instance f) *new-avg*) seen)
                                    (restart-frame f c)))))
                 (run-avg frame)))
        "the handler restarts the frame")
    (destructuring-bind (&optional fields value operands locals description) seen
      (ok (equal "func 0 $avg, i32.div_s (body 2)" description))
      (ok (equal '(10 0) locals))
      (ok (equal '(10 0) operands))
      (ok (equal '(10) value))
      (ok (= 1 (length fields))))
    (let ((new-avg (first (module-funcs (instance-module instance)))))
      (ok (not (eq old-avg new-avg)) "the instance's module has the new $avg")
      (ok (eq :if (instruction-op (first (last (func-body new-avg))))))
      (ok (eq old-avg (frame-func frame)) "the frame keeps the body it entered with"))
    (ok (equal (list old-avg)
               (mapcar #'cdr (third (first (logged (frame-engine frame) :redefine)))))
        "the engine got the replaces: new $avg for old $avg")))

(deftest debug-fix-and-continue-other-restarts
  (let ((frame (stop-frame *avg* :at 2 :locals '(10 0) :operands '(10 0))))
    (flet ((with-handler (action)
             (handler-bind ((wasm-trap (lambda (c) (funcall action c))))
               (run-avg frame))))
      (ok (eq :retried (with-handler (lambda (c)
                                       (setf (frame-local (first (call-frames (wasm-stop-call c))) "n") 2)
                                       (retry-instruction c)))))
      (ok (eql 2 (svref (stub-frame-local-vector frame) 1)) "the fix: $n set by name")
      (ok (equal (list :returned frame '(-1))
                 (with-handler (lambda (c) (return-from-frame frame '(#xFFFFFFFF) c)))))
      (ok (equal '(:used (5)) (with-handler (lambda (c) (use-value '(5) c))))))))
