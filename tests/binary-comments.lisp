(in-package #:wasm-protocol/tests)

;;; The comments section (cl-stack.comments): every comment survives a save at its
;;; node and slot, the layout is pinned octet for octet, :comments nil.

(defparameter *rich*
  ";; lead
(module $c
  ;; type
  (type $t (func))
  ;; import
  (import `a` `b` (func $i (type $t)))
  ;; func
  (func $f (type $t)
    ;; first
    (if (i32.const 0)
      (then ;; then-trailing
      )
      (else nop ;; else-trailing
      ))
    (block $b
      (; in-block ;) nop
      ;; block-trailing
    )
    ;; func-trailing
  )
  ;; global
  (global i32 ;; init
    (i32.const 1))
  ;; table
  (table 2 funcref)
  ;; elem
  (elem (offset ;; offset
    (i32.const 0)) funcref (item ;; item0
    (ref.func $f)) (item (ref.null func) ;; item1
    ))
  ;; memory
  (memory 1)
  ;; data
  (data (offset ;; data-offset
    (i32.const 0)) `x`)
  ;; custom
  (@custom `c` `x`)
  ;; export
  (export `f` (func $f))
  ;; start
  (start $f)
  ;; tail
)"
  "A comment at every kind of site; each text says where it is.")

(defun kinds-and-texts (comments)
  (mapcar (lambda (c) (list (comment-kind c) (comment-text c))) comments))

(deftest comments-survive-a-save
  (let* ((source (m *rich*))
         (sites (comment-sites source)))
    (ok (= 24 (length sites)) "the source has every site")
    (ok (equal sites (comment-sites (read-wasm (outcome-octets (lambda () (write-wasm source))))))
        "same texts at the same nodes and slots")
    (ok (equal sites (comment-sites (module-binary-form source))))
    (ok (member '(" else-trailing" :if :else-trailing) sites :test #'equal))
    (ok (member '(" item0" :ref.func :leading) sites :test #'equal))
    (let* ((saved (read-wasm (write-wasm source)))
           (blk (find-op :block (func-body (first (module-funcs saved))))))
      (ok (equal '((:line " lead")) (kinds-and-texts (node-comments saved))))
      (ok (equal '((:block " in-block "))
                 (kinds-and-texts (node-comments (first (instruction-body blk)))))
          "kinds survive"))))

(deftest comments-nil
  (let* ((source (m *rich*))
         (bare (write-wasm source :comments nil)))
    (ok (null (comment-sites (read-wasm bare))) "none written")
    (ok (null (custom-named (read-wasm bare :comments nil) "cl-stack.comments")))
    (ok (null (comment-sites (module-binary-form source :comments nil))))
    (ok (equalp (write-wasm (m "(module (func $f) (export `f` (func $f)))"))
                (write-wasm (m "(module ;; x
 (func $f) (export `f` (func $f)))") :comments nil))
        "no comments: no section"))
  (let* ((octets (write-wasm (m *rich*)))
         (mod (read-wasm octets :comments nil))
         (section (custom-named mod "cl-stack.comments")))
    (ok section "reading with :comments nil keeps the section as a custom field")
    (ok (null (comment-sites mod)))
    (ok (equalp octets (outcome-octets
                        (lambda () (write-wasm (read-wasm octets :names nil :comments nil)))))
        "kept name and comments sections are written as is, and no others")))

(defparameter *commented*
  ";; m
(module
  ;; f
  (func $f
    ;; i
    nop
    (block ;; b
    ))
  (; end ;))")

(deftest comments-section-layout
  (let* ((octets (write-wasm (m *commented*)))
         (fields (module-fields (read-wasm octets :names nil :comments nil)))
         (section (car (last fields))))
    (ok (equal '("name" "cl-stack.comments")
               (mapcar #'custom-name (last fields 2)))
        "the comments section comes last, after the name section")
    (ok (null (custom-placement section)))
    (ok (equalp (octets 1 5                                ; version 1, 5 entries
                        0 0 1 0 2 " m"                     ; module, leading, line
                        0 1 1 1 5 " end "                  ; module, trailing, block
                        1 3 0 0 1 0 2 " f"                 ; func 0, leading
                        2 3 0 0 0 0 1 0 2 " i"             ; func 0 body, insn 0, leading
                        2 3 0 0 1 1 1 0 2 " b")            ; func 0 body, insn 1, trailing
                (custom-bytes section))))
  (let* ((octets (write-wasm (m "(module
  (table 1 funcref)
  (func $f (if (i32.const 0) (then nop) (else nop ;; e
  )))
  (elem (i32.const 0) funcref (item (ref.null func)) (item ;; k1
    (ref.func $f))))")))
         (section (custom-named (read-wasm octets :comments nil) "cl-stack.comments")))
    (ok (equalp (octets 1 2
                        2 3 0 0 1 2 1 0 2 " e"              ; func 0 body, insn 1 (if), else-trailing
                        2 9 0 3 1 0 0 1 0 3 " k1")          ; elem 0, item 1, insn 0, leading
                (and section (custom-bytes section))))))

(deftest comments-on-commented-fields
  (let ((mod (read-wasm (write-wasm (m *rich*)))))
    (ok (equal '(" custom") (mapcar #'comment-text (node-comments (custom-named mod "c")))))
    (ok (equal '(" start") (mapcar #'comment-text (node-comments (module-start mod)))))
    (ok (equal '(" tail") (mapcar #'comment-text (node-trailing-comments mod))))))
