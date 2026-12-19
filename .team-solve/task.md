---
system: wasm-protocol
test-system: wasm-protocol/tests
brief: ../lane-cl-stack-wasm-3/docs/capabilities/wasm.md
---

# WebAssembly 3.0, slice 3: typed function references (wasm-protocol#32)

Implement the brief's section "WebAssembly 3.0, slice 3: typed function
references" in wasm-protocol (part of #4, epic cl-stack#946):

- Model: `ref-type-heap-type` `:func`, `:extern` or an `idx`; new `table-init`
  slot (exported), NIL = null.
- WAT reader and printer: `(ref null? ht)` value types, table init
  expressions, `call_ref`, `return_call_ref`, `ref.as_non_null`, `br_on_null`,
  `br_on_non_null`, `ref.null $t`; `funcref` / `externref` printed for the
  nullable abstract types.
- Binary reader and writer: 0x63 / 0x64 + s33 heap type, short 0x70 / 0x6F,
  table 0x40 0x00 form, opcodes 0x14 0x15 0xD4 0xD5 0xD6.
- Validator: subtyping, `ref.func` typed non-null, non-defaultable locals
  (`"uninitialized local"`), non-null tables need init, the new instructions,
  `"unknown type"` for bad heap type indices.
- Engine protocol: traps `wasm-null-reference`, `wasm-null-function-reference`
  (exported, under `wasm-trap`); import matching with subtyping; snapshots keep
  table init expressions.

Acceptance: `tests/spec-3.lisp` over the 81 frozen wg-3.0 files (13 new),
`tests/typed-refs.lisp`, the new rows in `tests/engine-conditions.lisp`, the
counts in `tests/engine-runner-3.lisp` / `tests/engine-runner-spec.lisp`.
Every existing test stays green.

Do not edit `tests/` (fixtures included), this file or the brief. Version bump
to 0.10.0 in the .asd and the README status line are part of the work.
Lisp files: lisp-mcp edits only (mcp__lisp-code__*), live image through
mcp__lisp-image__* with a connection named after your step; disconnect it
(kill) when you finish.
