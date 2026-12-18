(in-package #:wasm-protocol/tests)

(defun data-of (strings)
  "Bytes of an active data segment whose strings are STRINGS (WAT text)."
  (data-bytes (first (module-datas
                      (m (concatenate 'string "(module (memory 1) (data (i32.const 0) "
                                      strings "))"))))))

(defun export-name-of (string)
  (export-name (first (module-exports
                       (m (concatenate 'string "(module (func (export " string ")))"))))))

(deftest string-bytes
  (loop for (text expected) in
        (list (list "`abc`" (bytes 97 98 99))
              (list "``" (bytes))
              (list "`\\t\\n\\r\\`\\'\\\\`" (bytes 9 10 13 34 39 92))
              (list "`\\00\\ff\\7F`" (bytes 0 255 127))
              (list "`\\u{41}\\u{e9}\\u{20ac}\\u{1f600}`"
                    (bytes 65 195 169 226 130 172 240 159 152 128))
              (list "`\\u{0}\\u{10ffff}`" (bytes 0 244 143 191 191))
              (list "`\\u{1_0}`" (bytes 16))
              (list "`a` `b`" (bytes 97 98))
              (list (concatenate 'string "`" (string (code-char 233)) "`") (bytes 195 169)))
        do (ok (equalp expected (data-of text)) text)))

(deftest string-malformed
  (loop for text in
        (list "`\\u{d800}`" "`\\u{dfff}`" "`\\u{110000}`" "`\\u{}`" "`\\x`" "`\\0`"
              "`\\u41`" "`abc"
              (format nil "`a~%b`")
              (concatenate 'string "`a" (string #\Tab) "b`")
              (concatenate 'string "`a" (string (code-char 127)) "b`"))
        do (ok (syntax-error-of (data-of text)) (format nil "~S is malformed" text))))

(deftest names-are-utf-8-strings
  (ok (equal (string (code-char 233)) (export-name-of "`\\u{e9}`")))
  (ok (equal (string (code-char 233)) (export-name-of "`\\c3\\a9`")))
  (ok (equal "a b" (export-name-of "`a b`")))
  (let ((imp (first (module-imports (m "(module (import `\\u{e9}` `x\\u{e9}` (func)))")))))
    (ok (equal (string (code-char 233)) (import-module imp)))
    (ok (equal (concatenate 'string "x" (string (code-char 233))) (import-name imp))))
  (ok (syntax-error-of (export-name-of "`\\ff`")))
  (ok (syntax-error-of (export-name-of "`\\c0\\80`")))
  (ok (syntax-error-of (export-name-of "`\\ed\\a0\\80`")) "encoded surrogate"))

(deftest octet-and-pathname-sources
  (let ((octets (bytes 40 109 111 100 117 108 101 32 40 102 117 110 99 41 41)))
    (ok (wasm-equal (m "(module (func))") (read-wat octets))))
  (ok (syntax-error-of (read-wat (bytes 40 109 111 100 117 108 101 32 255 41))))
  (ok (typep (read-wat (fixture "inline-module.wast")) 'wasm-module))
  (with-input-from-string (in "(module (memory 1))")
    (ok (= 1 (length (module-memories (read-wat in)))))))
