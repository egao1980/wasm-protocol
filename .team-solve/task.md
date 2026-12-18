---
system: wasm-protocol
test-system: wasm-protocol/tests
brief: ../lane-cl-stack-wasm-valid/docs/capabilities/wasm.md
---

# Slice 3: validator, typing of a bare instruction sequence (wasm-protocol#3)

Implement the slice-3 section of the brief ("Slice 3: validation") in
`wasm-protocol`, epic egao1980/cl-stack#946:

- `validate-module`: the WebAssembly 2.0 validation algorithm (no SIMD) over
  the model: operand and control stacks per expression, limits, constant
  expressions, imports, elem and data segments, declared function references
  for `ref.func`, start, unique export names, one memory. Checks in the
  reference interpreter's order (`valid.ml`), messages in its wording, so the
  spec suite's `assert_invalid` text is a prefix of the message.
- `type-instructions`: types a list of instruction nodes against a module as
  context; returns results, the params it takes from an empty stack (deepest
  first) and whether the end is stack-polymorphic; `:results` for sequences
  that branch to the outermost label or return.
- `validate-fields`: new fields, or redefinitions (`:replaces` alist), checked
  against a module without checking the rest again; a redefinition that
  changes a type rechecks the module's fields that refer to it.
- `val-type-matches-p`: generic function, the one place type matching happens
  (3.0 subtyping later).
- Condition `wasm-validation-error` (under `wasm-error`): message, field,
  index (an `idx` with the field's name), instruction, path, expected, actual;
  report text as the brief shows. Restart `skip-field` (the existing one) to
  go on with the next field.
- Per-op signatures as a data table in `ops.lisp`, not `cond` chains. No
  state kept in the module. No new dependencies. Must run on SBCL, CCL, ECL
  and ABCL.

Done when `wasm-protocol/tests` passes: the hand-written cases in
`tests/validate.lisp`, and `tests/validate-spec.lisp` over the 90 spec
fixtures: all 1477 `assert_invalid` modules refused with the spec's message,
all 1243 valid modules (module, assert_trap, assert_unlinkable) accepted from
text and after `write-wasm` / `read-wasm`. Slice-1 and slice-2 tests keep
passing.

Not here: 3.0 rules (#4; keep the room the brief's "3.0 room" row describes),
execution (slice 4), REPL input rules (slice 7), the use-value naming bug #8.
Do not bump the `.asd` version (the release step does it: 0.3.0).
