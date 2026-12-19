(in-package #:wasm-protocol/debug-tests)

;;; Slice 9 (wasm-protocol#56): eval-in-frame and redefine-fields take WAT forms.

(deftest forms-eval-in-frame
  (let* ((frame (locals-frame))
         (engine (frame-engine frame)))
    (ok (equal '(10) (eval-in-frame frame '((local.get $sum)))) "ids of locals resolve")
    (ok (equal '(0 10) (eval-in-frame frame '(local.get $n local.get 0))) "flat items")
    (let ((insns (second (first (logged engine :eval)))))
      (ok (eq :local.get (instruction-op (first insns))))
      (ok (eql 0 (idx-value (first (instruction-args (first insns)))))))
    (ok (access-error-p (caught (eval-in-frame frame '((func $x)))) "not instructions"))
    (ok (validation-error-p (caught (eval-in-frame frame '((local.set $n (i64.const 1)))))
                            "type mismatch"))
    (ok (= 2 (length (logged engine :eval))))))

(deftest forms-redefine-fields
  (let* ((instance (live-instance))
         (old-f (first (module-funcs (instance-module instance))))
         (fields (redefine-fields instance '((func $f (result i32) (i32.const 2))
                                             (func $h (result i32) (call $f)))))
         (entries (logged (instance-engine instance) :redefine)))
    (ok (equal '("f" "h") (mapcar #'func-name fields)))
    (ok (= 1 (length entries)))
    (destructuring-bind (&optional e-instance e-fields e-replaces e-module) (first entries)
      (declare (ignore e-module))
      (ok (eq instance e-instance))
      (ok (equal fields e-fields))
      (ok (and (= 1 (length e-replaces)) (eq old-f (cdr (first e-replaces))))
          "$f redefines the old $f")))
  (let ((instance (live-instance)))
    (ok (access-error-p (caught (redefine-fields instance '(i32.const 1))) "not module fields"))))
