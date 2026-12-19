---
system: wasm-protocol
test-system: wasm-protocol/tests
brief: ../lane-cl-stack-wasm-snapshot/docs/capabilities/wasm.md
---

# Slice 6: snapshot-instance

Implement "## Slice 6: snapshots (save an idle instance as a standard module)" of the brief. Slice 6 is locked: its Surface, tables, conditions, messages and Locked decisions are the contract. The tests in `tests/snapshot-*.lisp` are the spec.

- `snapshot-instance` (protocol generic, one argument `instance`): replaces the slice-4 reserved operation (lambda list `(object &rest args)` goes). Method on `wasm-instance`: `:snapshot` capability check (`wasm-not-supported`, operation `snapshot-instance`), then `wasm-call-running` when `engine-calls` of the instance's engine is non-empty, then builds a new `wasm-module` from the public engine interface only (`instance-module`, `instance-extern`, `global-value`, `memory-size` / `memory-read`, `table-size` / `table-ref`, `engine-calls`, `segment-dropped-p`). Default method on T: `wasm-not-supported`. The instance and its module are not modified.
- What the snapshot holds: the brief's table (start dropped; mutable globals as one constant instruction; memory / table min = current size; data segments passive, empty when dropped; element segments declarative when dropped, passive otherwise; imports kept and never read), then generated active data segments (16-zero rule, signed i32 offsets) and active element segments (runs of non-null elements), no names, no comments. The result validates and round-trips through `write-wasm` / `read-wasm`. Memories may be large (a test uses 32769 pages through a sparse memory): read them in bounded chunks.
- `segment-dropped-p (instance kind index)`: engine generic, no default method.
- Conditions: `wasm-snapshot-error` (under `wasm-error`; readers `-instance`, `-message`; initargs `:instance :message`), `wasm-call-running` (`:calls`, reader `wasm-call-running-calls`), `wasm-snapshot-value-error` (`:extern :index :value`, readers `-extern`, `-index`, `-value`; restart `use-null`). Reports as in the brief.
- `use-null (&optional condition)` restart function; `control-error` without the restart.
- Capability row: `:snapshot` operations `(snapshot-instance segment-dropped-p)`.
- The new names are already exported from `src/package.lisp` (part of the contract).
- Docstrings on every new public symbol; a README line for snapshots; bump `wasm-protocol.asd` to 0.6.0.
- The existing suite stays green.
