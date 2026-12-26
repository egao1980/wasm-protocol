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
   #:func-code
   #:code-length
   #:code-values
   #:pack-code
   #:compact-opcodes
   #:compact-arm
   #:compact-arm-tags
   #:compact-arm-operands
   #:compact-extra-op
   #:compact-extra-argument
   #:compact-extra-type
   #:compact-extra-body
   #:compact-extra-else
   #:compact-extra-nparams
   #:compact-extra-nresults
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
   #:wasm-validation-error-actual
   ;; engine protocol (slice 4): values
   #:wasm-float
   #:wasm-float-p
   #:make-wasm-float
   #:wasm-float-kind
   #:wasm-float-bits
   #:wasm-float-number
   #:wasm-float-nan-p
   #:wasm-float-canonical-nan-p
   #:wasm-float-arithmetic-nan-p
   #:wasm-signed
   #:wasm-unsigned
   #:to-wasm-value
   #:wasm-value-equal
   ;; engines, instances, calls
   #:wasm-engine
   #:engine-max-depth
   #:engine-fuel
   #:wasm-instance
   #:instance-engine
   #:instance-module
   #:instantiate
   #:engine-instantiate
   #:invoke
   #:call-function
   #:instance-exports
   #:instance-export
   #:instance-extern
   ;; externs and state
   #:wasm-extern
   #:function-extern
   #:global-extern
   #:memory-extern
   #:table-extern
   #:extern-kind
   #:extern-type
   #:global-value
   #:memory-size
   #:memory-grow
   #:memory-read
   #:memory-write
   #:table-size
   #:table-grow
   #:table-ref
   ;; host functions
   #:host-function
   #:make-host-function
   #:host-function-type
   #:host-function-function
   #:host-function-name
   ;; traps and engine conditions
   #:wasm-trap
   #:wasm-trap-message
   #:wasm-trap-instance
   #:wasm-trap-field
   #:wasm-trap-index
   #:wasm-trap-instruction
   #:wasm-trap-path
   #:wasm-trap-element
   #:wasm-unreachable
   #:wasm-out-of-bounds
   #:wasm-memory-out-of-bounds
   #:wasm-table-out-of-bounds
   #:wasm-integer-divide-by-zero
   #:wasm-integer-overflow
   #:wasm-invalid-conversion
   #:wasm-indirect-call-type-mismatch
   #:wasm-undefined-element
   #:wasm-uninitialized-element
   #:wasm-exhaustion
   #:wasm-call-stack-exhausted
   #:wasm-fuel-exhausted
   #:wasm-host-error
   #:wasm-host-error-cause
   #:wasm-host-error-function
   #:wasm-host-error-arguments
   #:wasm-link-error
   #:wasm-link-error-message
   #:wasm-link-error-import
   #:wasm-link-error-extern
   #:wasm-value-error
   #:wasm-value-error-message
   #:wasm-value-error-value
   #:wasm-value-error-type
   #:wasm-access-error
   #:wasm-access-error-message
   #:wasm-access-error-object
   #:wasm-not-supported
   #:wasm-not-supported-operation
   #:wasm-not-supported-capability
   ;; capabilities and reserved operations (#2, #3)
   #:*engine-capabilities*
   #:known-capabilities
   #:capability-description
   #:capability-operations
   #:operation-capability
   #:engine-capabilities
   #:engine-capability-p
   #:require-capability
   #:call-frames
   #:step-call
   #:interrupt-call
   #:redefine-fields
   #:snapshot-instance
   ;; debugger (slice 5, #19): running calls
   #:wasm-call
   #:call-engine
   #:call-fuel
   #:call-max-depth
   #:call-depth
   #:*current-call*
   #:engine-calls
   ;; frames
   #:wasm-frame
   #:frame-call
   #:frame-instance
   #:frame-function
   #:frame-func
   #:frame-instruction
   #:frame-path
   #:frame-locals
   #:frame-local
   #:frame-local-names
   #:frame-local-types
   #:frame-operands
   #:frame-entry-p
   #:frame-live-p
   #:frame-description
   #:eval-in-frame
   #:engine-eval-in-frame
   ;; restarts
   #:retry-instruction
   #:restart-frame
   #:return-from-frame
   #:step-into
   #:step-over
   #:step-out
   ;; stops
   #:wasm-stop
   #:wasm-stop-call
   #:wasm-interrupted
   #:wasm-break
   #:wasm-stepped
   #:wasm-breakpoint-reached
   #:wasm-break-breakpoint
   ;; stepping and breakpoints
   #:wasm-breakpoint
   #:breakpoint-function
   #:breakpoint-instruction
   #:add-breakpoint
   #:remove-breakpoint
   #:engine-breakpoints
   ;; redefinition
   #:engine-redefine-fields
   ;; type index space (#18)
   #:module-type-space
   #:module-index-space
   #:segment-dropped-p
   #:use-null
   #:wasm-snapshot-error
   #:wasm-snapshot-error-instance
   #:wasm-snapshot-error-message
   #:wasm-call-running
   #:wasm-call-running-calls
   #:wasm-snapshot-value-error
   #:wasm-snapshot-value-error-extern
   #:wasm-snapshot-value-error-index
   #:wasm-snapshot-value-error-value
   #:split-wat-input
   #:table-init
   #:wasm-null-reference
   #:wasm-null-function-reference
   #:tag
   #:tag-name
   #:tag-type-use
   #:module-tags
   #:tag-extern
   #:make-host-tag
   #:exception-object
   #:make-exception-object
   #:exception-object-tag
   #:exception-object-values
   #:throw-exception
   #:wasm-exception
   #:wasm-exception-object
   #:wasm-exception-tag
   #:wasm-exception-values
   #:tag-extern-name
   #:struct-type
   #:struct-type-fields
   #:array-type
   #:array-type-field
   #:field-type
   #:field-type-name
   #:field-type-storage
   #:field-type-mutable
   #:rec-group
   #:rec-group-types
   #:gc-struct
   #:gc-array
   #:i31
   #:make-i31
   #:i31-value
   #:gc-struct-type
   #:gc-struct-field
   #:gc-array-type
   #:gc-array-length
   #:gc-array-element
   #:wasm-cast-failure
   #:wasm-array-out-of-bounds
   #:canonical-type
   #:canonical-type-kind
   #:canonical-type-final
   #:canonical-type-supertype
   #:canonical-type-depth
   #:module-type-identities
   #:func-type-identity
   #:canonical-subtype-p
   #:canonical-heap-type
   #:heap-type-subtype-p
   #:extern-type-identity
   #:value-type-identity
   #:ref-value-matches-p
   #:value-constant
   #:read-wat-forms
   #:wat
   #:wat-forms
   #:wat-readtable
   #:wat-reader-error
   #:to-wasm-values
   #:node-position
   #:define-wat-macro
   #:wat-macroexpand))

(in-package #:wasm-protocol)
