(in-package #:wasm-protocol/tests)

;;; split-wat-input (wasm-protocol#27): top-level items of REPL input.

(defun split-texts (source)
  (mapcar (lambda (item)
            (destructuring-bind (kind start end) item
              (list kind (subseq source start end))))
          (split-wat-input source)))

(deftest split-input-kinds
  (ok (null (split-wat-input "")))
  (ok (null (split-wat-input (format nil "  ~%	"))))
  (ok (equal '((:field "(func $f (result i32) (i32.const 1))")
               (:instruction "(call $f)"))
             (split-texts "(func $f (result i32) (i32.const 1)) (call $f)")))
  (ok (equal '((:module "(module (func))")) (split-texts "(module (func))")))
  (ok (equal '((:instruction "i32.const") (:instruction "1") (:instruction "drop"))
             (split-texts "i32.const 1 drop")))
  (ok (equal '((:field "(@custom \"x\" \"y\")") (:field "(memory 1)"))
             (split-texts "(@custom \"x\" \"y\") (memory 1)"))))

(deftest split-input-comments
  (let ((src (format nil ";;@think 1~%;; why~%(func $f)~%~%(; block (; nested ;) ;)~%(call $f) ;; tail~%")))
    (ok (equal (list (list :field (format nil ";;@think 1~%;; why~%(func $f)"))
                     (list :instruction (format nil "(; block (; nested ;) ;)~%(call $f) ;; tail")))
               (split-texts src))))
  (ok (equal (list (list :comment (format nil ";; only~%(; this ;)")))
             (split-texts (format nil ";; only~%(; this ;)~%"))))
  (testing "parens and comment marks inside strings do not cut"
    (ok (equal '((:field "(data (i32.const 0) \"a)(;b\\\"\")") (:instruction "nop"))
               (split-texts "(data (i32.const 0) \"a)(;b\\\"\") nop")))))

(deftest split-input-spans
  (let* ((src (format nil "(func $a)~c~%(call $a)" #\Return))
         (items (split-wat-input src)))
    (ok (= 2 (length items)))
    (ok (string= "(call $a)" (subseq src (second (second items)) (third (second items))))))
  (ok (every (lambda (item) (and (<= 0 (second item) (third item) 11)))
             (split-wat-input " (func) nop "))))

(deftest split-input-errors
  (ok (signals (split-wat-input "(func") 'wat-syntax-error))
  (ok (signals (split-wat-input "(func))") 'wat-syntax-error))
  (ok (signals (split-wat-input "\"open") 'wat-syntax-error))
  (ok (signals (split-wat-input "(; open") 'wat-syntax-error)))
