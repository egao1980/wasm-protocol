(defpackage #:wasm-protocol
  (:nicknames #:stack-wasm)
  (:use #:cl)
  (:export
   ;; conditions and restarts
   #:wasm-error
   #:wat-syntax-error #:wat-syntax-error-line #:wat-syntax-error-column
   #:wat-syntax-error-message
   #:wat-unknown-identifier #:wat-unknown-identifier-name
   #:wat-unknown-identifier-space
   #:skip-field
   ;; reading, printing, equality
   #:read-wat #:read-wat-input #:read-wast #:write-wat #:wasm-equal
   ;; nodes and comments
   #:wasm-node #:node-comments #:node-trailing-comments
   #:comment #:comment-kind #:comment-text #:make-comment
   ;; indices and types
   #:idx #:idx-value #:idx-name #:make-idx
   #:val-type #:num-type #:num-type-kind
   #:ref-type #:ref-type-nullable #:ref-type-heap-type #:make-val-type
   #:limits #:limits-min #:limits-max #:limits-address-type
   #:func-type #:func-type-params #:func-type-results
   #:type-use #:type-use-index #:type-use-params #:type-use-results
   ;; module and fields
   #:wasm-module #:module-name #:module-fields
   #:module-types #:module-imports #:module-funcs #:module-tables
   #:module-memories #:module-globals #:module-exports #:module-start
   #:module-elems #:module-datas #:module-customs
   #:type-def #:type-def-name #:type-def-type #:type-def-final
   #:type-def-supertypes
   #:func #:func-name #:func-type-use #:func-locals #:func-body
   #:table #:table-name #:table-limits #:table-ref-type
   #:memory #:memory-name #:memory-limits
   #:global #:global-name #:global-val-type #:global-mutable #:global-init
   #:wasm-import #:import-module #:import-name #:import-desc #:import-kind
   #:wasm-export #:export-name #:export-kind #:export-index
   #:start #:start-func
   #:element-segment #:elem-name #:elem-mode #:elem-table #:elem-offset
   #:elem-ref-type #:elem-items
   #:data-segment #:data-name #:data-mode #:data-memory #:data-offset
   #:data-bytes
   #:custom-section #:custom-name #:custom-bytes #:custom-placement
   ;; instructions
   #:instruction #:instruction-op #:instruction-args #:instruction-label
   #:instruction-block-type #:instruction-body #:instruction-else
   #:instruction-else-trailing-comments
   #:memarg #:memarg-offset #:memarg-align #:memarg-memory
   ;; .wast scripts
   #:wast-command #:wast-command-kind #:wast-command-line
   #:wast-command-module #:wast-command-module-form
   #:wast-command-module-source #:wast-command-module-name
   #:wast-command-name #:wast-command-action #:wast-command-expected
   #:wast-command-message
   #:wast-action #:wast-action-kind #:wast-action-module #:wast-action-name
   #:wast-action-args
   #:wasm-binary-error
   #:wasm-binary-error-offset
   #:wasm-binary-error-message
   #:wasm-custom-section-error
   #:wasm-custom-section-error-name
   #:skip-section
   #:wasm-encode-error
   #:wasm-encode-error-node
   #:wasm-encode-error-message
   #:write-wasm
   #:read-wasm
   #:module-binary-form
   ;; validation (slice 3)
   #:validate-module #:validate-fields #:type-instructions
   #:val-type-matches-p
   #:wasm-validation-error
   #:wasm-validation-error-message #:wasm-validation-error-field
   #:wasm-validation-error-index #:wasm-validation-error-instruction
   #:wasm-validation-error-path #:wasm-validation-error-expected
   #:wasm-validation-error-actual))

(in-package #:wasm-protocol)
