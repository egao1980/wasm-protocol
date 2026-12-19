---
system: wasm-protocol
test-system: wasm-protocol/tests
brief: ../lane-cl-stack-wasm-3/docs/capabilities/wasm.md
---

# WebAssembly 3.0, slice 1: multiple memories, 64-bit memories and tables (wasm-protocol#30)

Implement the brief's section "WebAssembly 3.0, slice 1: multiple memories,
64-bit memories and tables" in wasm-protocol (part of #4, epic cl-stack#946):

- WAT reader and printer: memory indices on loads, stores and `memory.*`;
  `i64` address types on memories and tables (fields, imports, inline data and
  elem); 64-bit offsets.
- Binary reader and writer: memarg bit 6 + memidx, memidx immediates on
  `memory.*`, limits flags 0x04 / 0x05 (u64 limits); shared flags malformed.
- Validator: any number of memories; address types for memory and table
  instructions, `call_indirect`, data and element offsets; 3.0 bounds and
  messages.
- Snapshots: every memory and table; i64 offsets for 64-bit ones.
- `.wast`: `(module definition …)` / `(module instance …)` commands.
- Conformance (`conformance/`): `spec-fixture-directory` / `spec-fixture-files`
  with `:suite` (`:wg-2.0` default, `:wg-3.0` recursive), `run-wast` names 3.0
  files by relative path, skips `spec-superseded-commands` and reports them in
  `wast-report-skipped`; runs `module-definition` / `module-instance`;
  `spectest` gets `table64`. Both new symbols are already exported from
  `conformance/package.lisp`.

Acceptance: `tests/spec-3.lisp` over the 66 frozen wg-3.0 files in
`tests/fixtures/spec-3.0/` (references in `tests/fixtures/reference-3.0/`),
`tests/memory64.lisp`, `tests/engine-runner-3.lisp`,
`tests/snapshot-memory64.lisp`, and the adjusted 2.0 counts in
`tests/validate-spec.lisp`, `tests/binary-spec.lisp`,
`tests/engine-runner-spec.lisp`. Every existing test stays green.

Do not edit `tests/` (fixtures included), this file or the brief. Version bump
to 0.8.0 in the .asd and the README status line are part of the work.
Lisp files: lisp-mcp edits only (mcp__lisp-code__*), live image through
mcp__lisp-image__* with a connection named after your step; disconnect it
(kill) when you finish.
