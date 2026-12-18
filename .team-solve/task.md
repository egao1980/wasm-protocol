---
system: wasm-protocol
test-system: wasm-protocol/tests
brief: ../lane-cl-stack-wasm-engine/docs/capabilities/wasm.md
---

# Slice 4: engine protocol and .wast conformance runner (wasm-protocol#13)

Implement the slice-4 section of the brief ("Slice 4: engine protocol and
conformance runner") in `wasm-protocol`, epic egao1980/cl-stack#946. The first
engine is egao1980/wasm-backend-lisp#1 (built from this contract, not here).

In `src/` (stub files `values.lisp`, `engine-conditions.lisp`, `engine.lisp`,
`host.lisp`, `capabilities.lisp`; the exports are already in `package.lisp`):

- Values: the `wasm-float` structure, `wasm-float` / `wasm-float-number`, the
  NaN predicates, `wasm-signed` / `wasm-unsigned`, `to-wasm-value`,
  `wasm-value-equal`. Exact rational rounding; no NaN through host floats.
- Conditions: `wasm-trap` and its subclasses with the default messages,
  `wasm-host-error`, `wasm-link-error`, `wasm-value-error`, `wasm-access-error`,
  `wasm-not-supported`; readers, initargs and reports as the brief says.
- Engines and instances: `wasm-engine` (max-depth 10000, fuel NIL),
  `wasm-instance`, the extern classes, `instantiate` (validation, import
  resolution, link errors with `use-value`), `invoke` (designators,
  conversion, arity, the `:fuel` capability check), `instance-export`,
  `extern-kind`, the protocol's checks around global / memory / table access,
  and the generic functions an engine implements.
- Host functions: `make-host-function`, `call-function` on them, host errors
  signalled from a handler of the original with `use-value`.
- Capabilities: `*engine-capabilities*` and its functions,
  `engine-capabilities`, `require-capability`; the reserved operations
  (`call-frames`, `step-call`, `interrupt-call`, `redefine-fields`,
  `snapshot-instance`) signal `wasm-not-supported`.

In `conformance/` (system `wasm-protocol/conformance`, package defined with its
exports; stub files `spectest.lisp`, `runner.lisp`): `run-wast`,
`run-wast-files`, the report and failure classes and `wast-report-summary`,
`make-spectest`, `spec-fixture-directory`, `spec-fixture-files`.

Done when `wasm-protocol/tests` passes: the 67 tests of package
`wasm-protocol/engine-tests` (`tests/engine-*.lisp`, run against the test
double `tests/test-engine.lisp` and the scripts in `tests/fixtures/engine/`),
including the runner over all 90 spec fixtures (every file reports, all 1300
`assert_malformed` and 1477 `assert_invalid` pass). The slice 1-3 tests keep
passing. Portable CL for SBCL, CCL, ECL and ABCL. No new dependencies.

Not here: the interpreter (wasm-backend-lisp#1; the test engine in `tests/`
is a test double and stays there), frames, restarts of traps, stepping,
interrupt, redefinition (wasm-backend-lisp#2), snapshots
(wasm-backend-lisp#3), 3.0 execution (#4; keep the room the brief's "3.0
room" row describes). Do not touch `src/binary-io.lisp`,
`src/binary-reader.lisp`, `src/binary-writer.lisp` (another lane). Do not bump
the `.asd` version (the release step does it: 0.4.0).
