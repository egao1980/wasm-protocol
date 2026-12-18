(in-package #:wasm-protocol/tests)

(defun const-arg (type literal)
  "The immediate of (TYPE.const LITERAL) read inside a function."
  (let ((f (first-func (format nil "(module (func (~A.const ~A) drop))" type literal))))
    (first (instruction-args (first (func-body f))))))

(defun const-malformed-p (type literal)
  (syntax-error-of (const-arg type literal)))

(deftest integer-literals
  (loop for (type literal value) in
        '(("i32" "0" 0) ("i32" "-1" -1) ("i32" "+7" 7)
          ("i32" "0xffffffff" -1) ("i32" "4294967295" -1)
          ("i32" "2147483647" 2147483647) ("i32" "-2147483648" -2147483648)
          ("i32" "0x80000000" -2147483648) ("i32" "1_000" 1000)
          ("i32" "0x1_0" 16) ("i32" "0xFF" 255) ("i32" "-0x10" -16)
          ("i64" "0xffffffffffffffff" -1)
          ("i64" "-9223372036854775808" -9223372036854775808)
          ("i64" "18446744073709551615" -1)
          ("i64" "0x7fff_ffff_ffff_ffff" 9223372036854775807))
        do (ok (eql value (const-arg type literal))
               (format nil "~A.const ~A" type literal))))

(deftest integer-literals-malformed
  (loop for (type literal) in
        '(("i32" "4294967296") ("i32" "-2147483649") ("i32" "0x100000000")
          ("i64" "18446744073709551616") ("i64" "-9223372036854775809")
          ("i32" "1__0") ("i32" "_1") ("i32" "1_") ("i32" "0x_1")
          ("i32" "0x") ("i32" "1x") ("i32" "1.0") ("i32" "nan"))
        do (ok (const-malformed-p type literal)
               (format nil "~A.const ~A is malformed" type literal))))

(deftest float-literals-f32
  (loop for (literal bits) in
        '(("0" #x00000000) ("-0" #x80000000) ("+0.0" #x00000000)
          ("1" #x3f800000) ("1e0" #x3f800000) ("0.1" #x3dcccccd)
          ("1.5e+1" #x41700000) ("1_000.5" #x447a2000)
          ("0x1.8p1" #x40400000) ("0x1p-149" #x00000001)
          ("0x1.fffffep127" #x7f7fffff) ("-0x0p+0" #x80000000)
          ("inf" #x7f800000) ("-inf" #xff800000) ("+inf" #x7f800000)
          ("nan" #x7fc00000) ("-nan" #xffc00000)
          ("nan:0x1" #x7f800001) ("nan:0x200000" #x7fa00000)
          ("-nan:0x7fffff" #xffffffff) ("nan:0x40_0000" #x7fc00000))
        do (ok (eql bits (const-arg "f32" literal))
               (format nil "f32.const ~A" literal))))

(deftest float-literals-f64
  (loop for (literal bits) in
        '(("0.1" #x3fb999999999999a) ("-0x0p+0" #x8000000000000000)
          ("1" #x3ff0000000000000) ("4.9e-324" #x0000000000000001)
          ("0x1.fffffffffffffp1023" #x7fefffffffffffff)
          ("inf" #x7ff0000000000000) ("-inf" #xfff0000000000000)
          ("nan" #x7ff8000000000000) ("-nan" #xfff8000000000000)
          ("nan:0x8000000000000" #x7ff8000000000000)
          ("nan:0x1" #x7ff0000000000001)
          ("0x1p-1074" #x0000000000000001))
        do (ok (eql bits (const-arg "f64" literal))
               (format nil "f64.const ~A" literal))))

(deftest float-literals-malformed
  (loop for (type literal) in
        '(("f32" "0x1p128") ("f32" "-0x1p128") ("f32" "1e39")
          ("f64" "1e309") ("f32" "nan:0x0") ("f64" "nan:0x0")
          ("f32" "nan:0x800000") ("f64" "nan:0x10000000000000")
          ("f32" "1._0") ("f32" "0x1p") ("f32" "infinity") ("f32" "1e"))
        do (ok (const-malformed-p type literal)
               (format nil "~A.const ~A is malformed" type literal))))

(deftest float-bits-survive-round-trip
  (dolist (style '(:folded :flat))
    (let ((mod (m "(module (func
        (drop (f32.const nan:0x1)) (drop (f32.const -nan:0x7fffff))
        (drop (f32.const -0)) (drop (f32.const 0x1p-149))
        (drop (f64.const nan:0x1)) (drop (f64.const -0))
        (drop (f64.const 0x1.fffffffffffffp1023)) (drop (f64.const -inf))))")))
      (ok (round-trip-p mod style) (format nil "~A" style))
      (let ((again (read-wat (write-wat mod :style style))))
        (ok (equal '(#x7f800001 #xffffffff #x80000000 #x00000001
                     #x7ff0000000000001 #x8000000000000000
                     #x7fefffffffffffff #xfff0000000000000)
                   (loop for i in (func-body (first (module-funcs again)))
                         unless (eq :drop (instruction-op i))
                           collect (first (instruction-args i)))))))))
