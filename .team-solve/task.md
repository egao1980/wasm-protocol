---
system: wasm-protocol
test-system: wasm-protocol/tests
brief: /Users/nikolaimatiushev/Projects/cl-workspace/lane-cl-stack-wasm-debug/docs/capabilities/wasm.md
---

# The debugger, protocol part (wasm-protocol#19) and the type index space (#18)

Slice 5 of the brief, "Slice 5: the debugger (protocol)": calls, frames,
stops, restarts, stepping and breakpoints, interrupt, redefinition of a live
instance, `module-type-space`, and the additions to `read-wat-input`,
`type-instructions` and `invoke`. Read slices 1, 3 and 4 for the model, the
validator and the engine protocol. Not here: the interpreter (slice 5b,
wasm-backend-lisp#2), snapshots. Epic egao1980/cl-stack#946.

## The contract

Tests (package `wasm-protocol/debug-tests`, all part of `wasm-protocol/tests`):

- `tests/debug-package.lisp`: package and helpers.
- `tests/debug-stub-engine.lisp`: stub engines over plain data (calls, frames,
  a function cell) that record what the engine generic functions receive.
  Its `frame-local` takes integer locals only: names are the protocol's.
- `tests/debug-surface.lisp`: exports, capability rows, not-supported
  defaults, stop conditions and reports, `wasm-breakpoint`.
- `tests/debug-restarts.lisp`: restart functions, host errors as stops,
  `invoke :step`.
- `tests/debug-frames.lisp`: `frame-local` by name and its checks, local
  names and types, `frame-description`, `eval-in-frame`.
- `tests/debug-redefine.lisp`: `redefine-fields`.
- `tests/debug-types.lisp`: `module-type-space`, `read-wat-input :func`,
  `type-instructions :locals`.
- `tests/debug-example.lisp`: the protocol's side of "fix and continue".
- `tests/engine-capabilities.lisp` (slice 4, changed): the reserved-operation
  test calls `step-call` and `redefine-fields` with their new required
  arguments.

Stubs in `src/debug.lisp` (marked "Contract stub: to implement") and the new
keywords in `read-wat-input`, `type-instructions`, `invoke` are placeholders:
replace them. Keep `src/debug.lisp` or split it, as long as the `.asd`
loads it.

## Locked decisions (beyond the brief's text)

- Everything in the brief's Surface, with its lambda lists. The reserved
  operations keep their names: `call-frames (call &key start end)`,
  `step-call (function args &key fuel max-depth)`, `interrupt-call (call)`,
  `redefine-fields (instance source &key replaces)`; `snapshot-instance`
  stays reserved.
- Capability rows: `:live-frames` (call-frames eval-in-frame restart-frame
  return-from-frame), `:step` (step-call add-breakpoint remove-breakpoint),
  `:interrupt` (interrupt-call), `:redefine` (redefine-fields), in that order.
- Generic functions with a default (on T) that signals `wasm-not-supported`:
  `call-frames`, `step-call`, `add-breakpoint`, `remove-breakpoint`,
  `interrupt-call`. `eval-in-frame` and `redefine-fields` are generic
  functions whose protocol method checks the capability of the instance's
  engine (`(instance-engine (frame-instance frame))`) before anything else.
  `engine-calls` and `engine-breakpoints` default to `()`.
- `wasm-stop`: a condition mixin, slot `:call` (default NIL), reader
  `wasm-stop-call`. `wasm-trap` and `wasm-host-error` gain it as a parent.
  `wasm-interrupted` is a `wasm-trap` with message `"interrupted"`.
  `wasm-break (wasm-stop)` is not an error. `wasm-breakpoint-reached` initarg
  `:breakpoint`, reader `wasm-break-breakpoint`.
- Break report: `"stepped: "` / `"breakpoint: "` then the `frame-description`
  of the innermost frame of the stop's call, `(first (call-frames call :end 1))`.
- `wasm-breakpoint` initargs `:function` and `:instruction` (default NIL).
- `frame-description`: `func <index>[ $name][, <op>][ (<path words>)]`,
  index in the function index space (imports first), as the trap report's
  "where".
- `frame-local` / `(setf frame-local)`: the protocol's `:around` methods on
  `wasm-frame` turn a name string into the index, and refuse a name or index
  that is not a local (`wasm-access-error`, message starts `"unknown local"`)
  before the engine is called. Setf converts with `to-wasm-value` against the
  local's type; the engine method receives the index and the converted value.
- `frame-local-names` / `frame-local-types`: the func's type-use params (as
  the reader filled them; a type use by index has NIL names), then its locals.
- `eval-in-frame`: a string is read with `:module` and `:func`; a list of
  nodes is typed and passed as it is (same list). Type errors and reader
  errors pass through; params → `wasm-validation-error` `"type mismatch"`,
  expected the params, actual `()`. The protocol does not check threads: the
  engine's refusal passes through.
- Restart functions find their restart with `(find-restart name condition)`
  and signal `control-error` without one. `restart-frame` invokes its restart
  with FRAME; `return-from-frame` with FRAME and the converted VALUES. Both
  first check `frame-live-p` (`wasm-access-error` `"frame is not live"`, no
  restart invoked). `return-from-frame` converts VALUES against
  `(func-type-results (extern-type (frame-function frame)))` before invoking
  (arity or type: `wasm-value-error`).
- Host functions: `wasm-host-error` carries `:call *current-call*`; restarts
  `use-value` (as before) and `retry-instruction` (call the host function
  again), both with the condition.
- `invoke :step t`: capability `:step` (else `wasm-not-supported`, operation
  `invoke`), same argument checks, then `step-call` with the converted
  arguments and `:fuel` / `:max-depth`.
- `redefine-fields`: returns the fields (read, or given). Refusals and
  validation errors leave the engine uncalled and the instance's module as it
  was. The merged module is a fresh `wasm-module`; the old one is untouched.
- `module-type-space`: a fresh simple-vector of func-types, the type space
  `write-wasm` writes (the validator's `type-space` numbering); the module is
  not modified.

## Done when

`wasm-protocol/tests` passes: the new `tests/debug-*.lisp` (38 deftests) and
every earlier test. Portable CL (SBCL, CCL, ECL, ABCL). No new dependencies.
Do not bump the `.asd` version (the release step does). README: the new
surface, one line each group. A throwaway prototype of the protocol part (not
committed) passed all 38 new tests and the whole suite when the contract was
written.
