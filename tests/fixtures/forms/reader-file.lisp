;;; Fixture for tests/wat-reader.lisp: Lisp source that opts in to #w, compiled
;;; and loaded by the test.

(in-package #:wasm-protocol/tests)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (setf *readtable* (wasm-protocol:wat-readtable)))

(defparameter *reader-file-form*
  '#w(func $Add (result i32) ;; kept
       (i32.const 42)))

(defparameter *reader-file-module*
  (wasm-protocol:wat #w(module (func $Add (export "add") (result i32) (i32.const 0x2a)))))
