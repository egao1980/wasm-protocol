(in-package #:wasm-protocol/tests)

;;; Binary conditions, offsets and the skip-section restart.

(deftest binary-condition-hierarchy
  (ok (subtypep 'wasm-binary-error 'wasm-error))
  (ok (subtypep 'wasm-custom-section-error 'wasm-binary-error))
  (ok (subtypep 'wasm-encode-error 'wasm-error))
  (ok (not (subtypep 'wasm-encode-error 'wasm-binary-error))))

(deftest binary-condition-readers
  (let ((c (make-condition 'wasm-binary-error :offset 7 :message "bad")))
    (ok (eql 7 (wasm-binary-error-offset c)))
    (ok (equal "bad" (wasm-binary-error-message c)))
    (ok (stringp (princ-to-string c))))
  (let ((c (make-condition 'wasm-custom-section-error :offset 9 :message "bad" :name "name")))
    (ok (equal "name" (wasm-custom-section-error-name c)))
    (ok (eql 9 (wasm-binary-error-offset c))))
  (let* ((node (make-comment :line "x"))
         (c (make-condition 'wasm-encode-error :node node :message "no encoding")))
    (ok (eq node (wasm-encode-error-node c)))
    (ok (equal "no encoding" (wasm-encode-error-message c)))
    (ok (stringp (princ-to-string c)))))

(defun error-offset (octets)
  (let ((c (binary-error-of (read-wasm octets))))
    (and c (wasm-binary-error-offset c))))

(deftest binary-error-offsets
  (ok (eql 0 (error-offset (bytes))) "empty input")
  (ok (eql 0 (error-offset (bytes 0 97 115))) "short magic")
  (ok (eql 0 (error-offset (bytes 0 97 115 110 1 0 0 0))) "bad magic")
  (ok (eql 4 (error-offset (bytes 0 97 115 109 2 0 0 0))) "bad version")
  (ok (eql 8 (error-offset (octets *header* #x7f 0))) "unknown section id")
  (ok (eql 14 (error-offset (octets *header* 2 10 1 4 "ab" #xFF "c" 1 "f" 0 0)))
      "malformed UTF-8 in an import's module name: the bad octet")
  (let ((offset (error-offset (octets *header* 1 5 1 #x60 0 0))))
    (ok (and (integerp offset) (<= 8 offset 14)) "section runs past the end"))
  (let ((c (binary-error-of (read-wasm (octets *header* 1 5 1 #x60 0 0)))))
    (ok (typep c 'wasm-binary-error))
    (ok (and c (stringp (wasm-binary-error-message c))))))

(defparameter *bad-name-section*
  (octets *header* 0 8 4 "name" 1 5 1)
  "A name section whose function subsection claims 5 octets and has 1.")

(defparameter *bad-comments-section*
  (octets *header* 0 20 17 "cl-stack.comments" 9 0)
  "A comments section of version 9.")

(defparameter *dangling-comment*
  (octets *header* 0 28 17 "cl-stack.comments" 1 1 1 3 0 0 1 0 1 "x")
  "A comments section addressing func 0 in a module with no functions.")

(deftest custom-section-errors
  (loop for (octets name) in (list (list *bad-name-section* "name")
                                   (list *bad-comments-section* "cl-stack.comments")
                                   (list *dangling-comment* "cl-stack.comments"))
        do (let ((c (binary-error-of (read-wasm octets))))
             (ok (typep c 'wasm-custom-section-error) name)
             (ok (and c (equal name (wasm-custom-section-error-name c))))
             (ok (and c (integerp (wasm-binary-error-offset c))
                      (<= 8 (wasm-binary-error-offset c) (length octets)))))))

(defun read-skipping (octets)
  "(values module restart-seen-list) reading OCTETS, skipping bad custom sections."
  (let* ((seen '())
         (mod (handler-bind ((wasm-custom-section-error
                               (lambda (c)
                                 (push (and (find-restart 'skip-section c) t) seen)
                                 (skip-section c))))
                (read-wasm octets))))
    (values mod seen)))

(deftest skip-section-restart
  (loop for (octets name content) in (list (list *bad-name-section* "name" (bytes 1 5 1))
                                           (list *bad-comments-section* "cl-stack.comments" (bytes 9 0))
                                           (list *dangling-comment* "cl-stack.comments"
                                                 (octets 1 1 1 3 0 0 1 0 1 "x")))
        do (multiple-value-bind (mod seen) (read-skipping octets)
             (ok (equal '(t) seen) (format nil "~A: one error, with skip-section" name))
             (ok (equal '(custom-section) (class-names (module-fields mod))))
             (let ((custom (first (module-customs mod))))
               (ok (equal name (custom-name custom)))
               (ok (equalp content (custom-bytes custom)))
               (ok (null (custom-placement custom)))))))

(deftest skip-section-not-needed-when-kept
  (ok (equalp (bytes 1 5 1)
              (custom-bytes (custom-named (read-wasm *bad-name-section* :names nil) "name")))
      ":names nil reads no name section")
  (ok (equalp (bytes 9 0)
              (custom-bytes (custom-named (read-wasm *bad-comments-section* :comments nil)
                                          "cl-stack.comments")))
      ":comments nil reads no comments section"))

(deftest skip-section-function-without-restart
  (ok (null (skip-section)) "no restart active: returns NIL"))
