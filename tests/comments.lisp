(in-package #:wasm-protocol/tests)

(defun texts (comments)
  (mapcar (lambda (c) (list (comment-kind c) (comment-text c))) comments))

(defun lines (&rest strings)
  (format nil "~{~A~%~}" strings))

(deftest think-comment-leads-its-field
  (let* ((mod (m (lines "(module" "  ;;@think 3" "  (func $f)" "  (func $g))")))
         (f (first (module-funcs mod)))
         (g (second (module-funcs mod))))
    (ok (equal '((:line "@think 3")) (texts (node-comments f))))
    (ok (null (node-comments g)))
    (ok (null (node-comments mod)))
    (ok (null (node-trailing-comments mod)))))

(deftest block-comments-nest-and-keep-text
  (let ((f (first-func "(module (; a (; b ;) ;) (func))")))
    (ok (equal '((:block " a (; b ;) ")) (texts (node-comments f))))))

(deftest several-comments-in-order
  (let ((f (first-func (lines "(module" ";; one" "(; two ;) ;;three" "(func))"))))
    (ok (equal '((:line " one") (:block " two ") (:line "three"))
               (texts (node-comments f))))))

(deftest module-leading-and-trailing
  (let ((mod (m (lines ";; head" "(module" "  (func)" "  ;; tail" ")"))))
    (ok (equal '((:line " head")) (texts (node-comments mod))))
    (ok (equal '((:line " tail")) (texts (node-trailing-comments mod)))))
  (let ((mod (m (lines "(func)" ";; end of input"))))
    (ok (equal '((:line " end of input")) (texts (node-trailing-comments mod)))))
  (let ((mod (m "(func) ;; no newline at the end")))
    (ok (equal '((:line " no newline at the end")) (texts (node-trailing-comments mod))))))

(deftest instruction-comments
  (let ((body (func-body (first-func (lines "(module (func" "  i32.const 1 ;; two"
                                            "  i32.const 2" "  drop drop))")))))
    (ok (null (node-comments (first body))))
    (ok (equal '((:line " two")) (texts (node-comments (second body)))))))

(deftest folded-operand-comment
  (let ((body (func-body (first-func (lines "(module (func (drop (i32.add ;; c"
                                            "  (i32.const 1) (i32.const 2)))))")))))
    (ok (equal '(:i32.const :i32.const :i32.add :drop) (ops body)))
    (ok (equal '((:line " c")) (texts (node-comments (first body)))))
    (ok (every #'null (mapcar #'node-comments (rest body))))))

(deftest folded-plain-instruction-tail-comment
  (let ((body (func-body (first-func (lines "(module (func (drop (i32.const 1) ;; d" ")))")))))
    (ok (equal '(:i32.const :drop) (ops body)))
    (ok (equal '((:line " d")) (texts (node-comments (second body)))))))

(deftest block-and-branch-trailing-comments
  (let ((blk (first (func-body (first-func (lines "(module (func (block nop ;; t" ")))"))))))
    (ok (equal '((:line " t")) (texts (node-trailing-comments blk))))
    (ok (null (node-comments (first (instruction-body blk))))))
  (let ((if-insn (second (func-body (first-func (lines "(module (func (if (i32.const 0)"
                                                      "(then nop ;; t" ")"
                                                      "(else nop ;; e" "))))"))))))
    (ok (eq :if (instruction-op if-insn)))
    (ok (equal '((:line " t")) (texts (node-trailing-comments if-insn))))
    (ok (equal '((:line " e")) (texts (instruction-else-trailing-comments if-insn)))))
  (let ((if-insn (second (func-body (first-func (lines "(module (func i32.const 0 if nop ;; t"
                                                      "else nop ;; e" "end))"))))))
    (ok (equal '((:line " t")) (texts (node-trailing-comments if-insn))))
    (ok (equal '((:line " e")) (texts (instruction-else-trailing-comments if-insn))))))

(deftest header-comments
  (let ((f (first-func (lines "(module (func $f ;; h" "(param i32) nop))"))))
    (ok (equal '((:line " h")) (texts (node-comments (first (func-body f))))))
    (ok (null (node-trailing-comments f))))
  (let ((f (first-func (lines "(module (func $f ;; h" "(param i32)))"))))
    (ok (equal '((:line " h")) (texts (node-trailing-comments f)))))
  (let ((g (first (module-globals (m (lines "(module (global i32 ;; g" "(i32.const 0)))"))))))
    (ok (equal '((:line " g")) (texts (node-comments (first (global-init g))))))))

(deftest comments-print-back
  (let ((mod (m (lines ";; head"
                       "(module"
                       "  ;;@think 3"
                       "  (func $f (result i32)"
                       "    (; block ;) (i32.add ;; c"
                       "      (i32.const 1) (i32.const 2)))"
                       "  (func (block nop ;; t"
                       "  ) (if (i32.const 0) (then nop ;; th"
                       "  ) (else nop ;; el"
                       "  )))"
                       "  (; a (; nested ;) ;)"
                       "  ;; tail"
                       ")"))))
    (dolist (style '(:folded :flat))
      (let ((text (write-wat mod :style style)))
        (ok (contains ";;@think 3" text) (format nil "~A keeps ;;@think 3" style))
        (ok (contains "(; block ;)" text))
        (ok (contains "(; a (; nested ;) ;)" text))
        (ok (contains ";; head" text))
        (ok (contains ";; tail" text))
        (ok (contains ";; el" text))
        (ok (round-trip-p mod style) (format nil "~A round trip keeps comments" style))))))

(deftest comments-take-part-in-equality
  (ok (not (same-p (lines "(module ;; a" "(func))") (lines "(module ;; b" "(func))"))))
  (ok (not (same-p (lines "(module ;; a" "(func))") "(module (func))")))
  (ok (not (same-p "(module (; a ;) (func))" (lines "(module ;; a " "(func))"))))
  (ok (same-p (lines "(module ;; a" "(func))") (lines "(module" ";; a" "  (func))"))))
