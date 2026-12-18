(defsystem "wasm-protocol"
  :version "0.4.0"
  :description "WebAssembly modules as Lisp data for cl-stack: module model, WAT text with comments, binary format, validator, engine protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "encoding-protocol" "0.16.0"))
  :pathname "src"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "lexer")
               (:file "model")
               (:file "ops")
               (:file "numbers")
               (:file "parser")
               (:file "printer")
               (:file "wast")
               (:file "binary-io")
               (:file "binary-writer")
               (:file "binary-reader")
               (:file "validate-expr")
               (:file "validate")
               (:file "values")
               (:file "engine-conditions")
               (:file "engine")
               (:file "host")
               (:file "capabilities"))
  :in-order-to ((test-op (test-op "wasm-protocol/tests"))))

(defsystem "wasm-protocol/conformance"
  :description "Runs WebAssembly spec .wast scripts against any wasm-protocol engine; the spectest host module"
  :depends-on ("wasm-protocol")
  :pathname "conformance"
  :serial t
  :components ((:file "package")
               (:file "spectest")
               (:file "runner")))

(defsystem "wasm-protocol/tests"
  :depends-on ("wasm-protocol" "wasm-protocol/conformance" "rove")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "helpers")
               (:file "model")
               (:file "reader")
               (:file "numbers")
               (:file "strings")
               (:file "comments")
               (:file "printer")
               (:file "errors")
               (:file "input")
               (:file "redefine")
               (:file "wast")
               (:file "binary")
               (:file "binary-names")
               (:file "binary-comments")
               (:file "binary-errors")
               (:file "binary-spec")
               (:file "validate")
               (:file "validate-spec")
               (:file "engine-package")
               (:file "test-engine")
               (:file "engine-values")
               (:file "engine-conditions")
               (:file "engine-capabilities")
               (:file "engine-instantiate")
               (:file "engine-invoke")
               (:file "engine-state")
               (:file "engine-limits")
               (:file "engine-spectest")
               (:file "engine-runner")
               (:file "engine-runner-spec"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "Tests failed: ~A" (component-name c)))))
