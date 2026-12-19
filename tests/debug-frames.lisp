(in-package #:wasm-protocol/debug-tests)

;;; Slice 5: the protocol's part of frames: locals by name, local names and
;;; types, descriptions, eval-in-frame.

(defun locals-frame (&rest keys)
  "A frame of $f in *LOCALS-MODULE*: locals sum=10 n=0 tmp=f32 0 and an i64 0."
  (apply #'stop-frame *locals-module* :at 2
         :locals (list 10 0 (wasm-float :f32 0) 0) keys))

(deftest debug-frame-local-by-name
  (let* ((frame (locals-frame))
         (engine (frame-engine frame)))
    (ok (eql 0 (frame-local frame "n")))
    (ok (eql 10 (frame-local frame "sum")))
    (ok (equalp (wasm-float :f32 0) (frame-local frame "tmp")))
    (ok (equal '((1) (0) (2)) (logged engine :frame-local))
        "the engine receives the local's index")
    (ok (eql 10 (frame-local frame 0)) "an index passes as it is")))

(deftest debug-frame-local-unknown
  (let* ((frame (locals-frame))
         (engine (frame-engine frame)))
    (ok (access-error-p (caught (frame-local frame "nope")) "unknown local"))
    (ok (access-error-p (caught (frame-local frame 4)) "unknown local") "4 locals: 0 to 3")
    (ok (access-error-p (caught (frame-local frame -1)) "unknown local"))
    (ok (access-error-p (caught (setf (frame-local frame "nope") 1)) "unknown local"))
    (ok (access-error-p (caught (setf (frame-local frame 7) 1)) "unknown local"))
    (ok (null (stub-log engine)) "the engine is not called")))

(deftest debug-frame-local-setf-converts
  (let* ((frame (locals-frame))
         (engine (frame-engine frame)))
    (setf (frame-local frame "tmp") 1.5)
    (ok (equalp (wasm-float :f32 1.5) (svref (stub-frame-local-vector frame) 2))
        "a real for an f32 local becomes a wasm-float")
    (setf (frame-local frame 0) #xFFFFFFFF)
    (ok (eql -1 (svref (stub-frame-local-vector frame) 0)) "i32: unsigned in, signed stored")
    (setf (frame-local frame 3) -1)
    (ok (eql -1 (svref (stub-frame-local-vector frame) 3)))
    (ok (typep (caught (setf (frame-local frame "sum") 1.5)) 'wasm-value-error))
    (ok (typep (caught (setf (frame-local frame "n") (wasm-float :f32 1))) 'wasm-value-error))
    (ok (equal '(-1 0) (subseq (frame-locals frame) 0 2)) "unchanged after a refusal")
    (ok (equalp (list (list (wasm-float :f32 1.5) 2) '(-1 0) '(-1 3))
                (mapcar (lambda (entry) (list (first entry) (second entry)))
                        (logged engine :setf-frame-local)))
        "the engine receives converted values and indices only")))

(deftest debug-frame-local-names-and-types
  (let ((frame (locals-frame)))
    (ok (equal '("sum" "n" "tmp" nil) (frame-local-names frame)) "inline params, then locals")
    (ok (equal '(:i32 :i32 :f32 :i64) (mapcar #'type-key (frame-local-types frame)))))
  (let ((frame (stop-frame "(module (type $t (func (param i32 i64)))
                              (func $g (type $t) (local $x f64) nop))")))
    (ok (equal '(nil nil "x") (frame-local-names frame)) "a type use by index has no names")
    (ok (equal '(:i32 :i64 :f64) (mapcar #'type-key (frame-local-types frame)))))
  (let ((frame (stop-frame "(module (type $t (func (param i32 i64)))
                              (func $g (type $t) (param $a i32) (param $b i64) nop))")))
    (ok (equal '("a" "b") (frame-local-names frame)) "a type use with inline params")
    (ok (equal '(:i32 :i64) (mapcar #'type-key (frame-local-types frame)))))
  (let ((frame (stop-frame "(module (func (result i32) (i32.const 1)))")))
    (ok (null (frame-local-names frame)))
    (ok (null (frame-local-types frame)))))

(deftest debug-frame-description
  (ok (equal "func 0 $avg, i32.div_s (body 2)"
             (frame-description (stop-frame *avg* :at 2 :locals '(10 0)))))
  (ok (equal "func 0 $avg, local.get (body 0)"
             (frame-description (stop-frame *avg* :at 0 :locals '(10 0)))))
  (ok (equal "func 0 $avg (body 3)"
             (frame-description (stop-frame *avg* :instruction nil :path '(:body 3)
                                                  :locals '(10 0))))
      "at the end of the body: no instruction")
  (let* ((text "(module (import `m` `f` (func))
                  (func (param i32) (block (local.get 0) drop)))")
         (frame (stop-frame text :path '(:body 0 0))))
    (setf (slot-value frame 'instruction)
          (first (instruction-body (first (func-body (frame-func frame))))))
    (ok (equal "func 1, local.get (body 0 0)" (frame-description frame))
        "imports count; no name; a path into a block"))
  (let ((frame (stop-frame "(module (func $f (param i32) (if (local.get 0) (then nop) (else unreachable))))"
                           :path '(:body 1 :else 0))))
    (setf (slot-value frame 'instruction)
          (first (instruction-else (second (func-body (frame-func frame))))))
    (ok (equal "func 0 $f, unreachable (body 1 else 0)" (frame-description frame))
        "an else arm")))

(deftest debug-eval-in-frame-reads-and-types
  (let* ((frame (locals-frame))
         (engine (frame-engine frame)))
    (ok (equal '(10) (eval-in-frame frame "(local.get $sum)")) "ids of locals resolve")
    (let ((insns (second (first (logged engine :eval)))))
      (ok (eq frame (first (first (logged engine :eval)))))
      (ok (= 1 (length insns)))
      (ok (eq :local.get (instruction-op (first insns))))
      (ok (eql 0 (idx-value (first (instruction-args (first insns)))))))
    (ok (equal '(0 10) (eval-in-frame frame "(local.get $n) (local.get 0)")))
    (ok (equalp (list (wasm-float :f32 0)) (eval-in-frame frame "(local.get $tmp)"))
        "a local's type comes from the frame")
    (ok (= 3 (length (logged engine :eval))))))

(deftest debug-eval-in-frame-node-list
  (let* ((frame (locals-frame))
         (engine (frame-engine frame))
         (nodes (read-wat-input "(local.get 1)")))
    (ok (equal '(0) (eval-in-frame frame nodes)))
    (ok (equal nodes (second (first (logged engine :eval))))
        "a list of nodes is typed and passed as it is")
    (ok (validation-error-p (caught (eval-in-frame frame (read-wat-input "(local.get 9)")))
                            "unknown local 9"))
    (ok (= 1 (length (logged engine :eval))))))

(deftest debug-eval-in-frame-refusals
  (let* ((frame (locals-frame))
         (engine (frame-engine frame)))
    (ok (validation-error-p (caught (eval-in-frame frame "(local.set $n (i64.const 1))"))
                            "type mismatch")
        "typed with the frame's locals")
    (let ((c (caught (eval-in-frame frame "i32.add"))))
      (ok (validation-error-p c "type mismatch") "a sequence that takes operands")
      (ok (and (typep c 'wasm-validation-error)
               (equal '(:i32 :i32) (mapcar #'type-key (wasm-validation-error-expected c)))
               (null (wasm-validation-error-actual c)))
          "expected the params, actual ()"))
    (ok (access-error-p (caught (eval-in-frame frame "(func $q)")) "not instructions"))
    (ok (access-error-p (caught (eval-in-frame frame "(module)")) "not instructions"))
    (ok (typep (caught (eval-in-frame frame "(local.get $nope)")) 'wat-syntax-error)
        "reader errors pass through")
    (ok (null (logged engine :eval)) "the engine is not called")))

(deftest debug-eval-in-frame-thread-is-the-engines
  (let* ((frame (locals-frame :thread-ok nil))
         (engine (frame-engine frame))
         (c (caught (eval-in-frame frame "(local.get $sum)"))))
    (ok (access-error-p c "not the call's thread") "the engine's refusal passes through")
    (ok (= 1 (length (logged engine :eval))) "the protocol leaves the thread check to the engine")))
