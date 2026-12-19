# wasm-protocol

WebAssembly modules as Common Lisp data, for [cl-stack](https://github.com/egao1980/cl-stack): a module model, the text format (WAT) with comments kept, the binary format, a validator, and the generic functions an engine implements. Nick: `stack-wasm`.

**Status: alpha, 0.15.0.** Slices 1 to 6 of [cl-stack#946](https://github.com/egao1980/cl-stack/issues/946) work: the module model, the WAT reader and printer (WebAssembly 2.0 core) with comments kept, the binary reader and writer, the validator, the engine protocol with a `.wast` conformance runner, the debugger operations (running calls, frames, stops and restarts, stepping, interrupt, redefinition) and instance snapshots. WebAssembly 3.0 slice 1 is in: multiple memories, 64-bit memories and tables (memory64, table64), with the wg-3.0 spec files for them. Slice 2 too: tail calls (`return_call`, `return_call_indirect`). Slice 3: typed function references (`(ref null? $t)`, `call_ref`, `return_call_ref`, `ref.as_non_null`, `br_on_null`, `br_on_non_null`, table init expressions, non-null locals). Slice 4: exceptions (tags, `throw`, `throw_ref`, `try_table`, `exnref`, the `wasm-exception` condition, `assert_exception`). Slice 5: SIMD and relaxed SIMD (`v128`, every fixed-width and relaxed SIMD instruction, lane patterns and `either` in `.wast` results). Slice 6: garbage collection (struct and array types, packed fields, `rec` groups, `sub` / `final` and iso-recursive type equivalence, the `any` / `eq` / `i31` / `struct` / `array` / `none` / `nofunc` / `noextern` / `noexn` heap types, every `struct.*` / `array.*` / `i31.*` instruction, `ref.test`, `ref.cast`, `br_on_cast`, `ref.eq`, extern / any conversions, GC constant expressions, `gc-struct` / `gc-array` / `i31` values, `ref.host` and the GC result patterns in `.wast`). Canonical type identity (0.14.0): interned, `EQ`-comparable `canonical-type`s for defined types across modules, engines and threads (`module-type-identities`, `func-type-identity`, `canonical-subtype-p`, `heap-type-subtype-p`, `ref-value-matches-p`, `extern-type-identity`); the validator and linker use them, and linking computes each module's identities once. 0.15.0: `to-wasm-value` takes an optional type context, so a concrete reference type checks a value's kind (or identity); snapshots save a struct or array made by another module with this module's equivalent type. The first engine is [wasm-backend-lisp](https://github.com/egao1980/wasm-backend-lisp). Brief: [docs/capabilities/wasm.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/wasm.md). Claude does most of the typing here, I steer.

```lisp
(let ((m (stack-wasm:read-wat ";;@think 1
(func $add (export \"add\") (param $a i32) (param $b i32) (result i32)
  (i32.add (local.get $a) (local.get $b)))")))
  (stack-wasm:write-wat m :style :flat)          ; :folded is the default
  (stack-wasm:wasm-equal m (stack-wasm:read-wat (stack-wasm:write-wat m))))  ; => T
```

- `read-wat`: a whole module or bare fields; `read-wat-input`: what a REPL sends (fields or instructions, against an existing module); `read-wast`: spec test scripts.
- `read-wat-input ... :module m :redefine t`: a field may redefine the module's field of the same name and class (it takes the old index); the third value is the `((new . old) ...)` alist for `validate-fields :replaces`.
- `split-wat-input`: the top-level items of REPL input as `(kind start end)` (`:module`, `:field`, `:instruction`, or `:comment` for comments only), each with its leading comments, so a caller can cut mixed input (fields, then instructions) into runs.
- Comments (`;;`, `(; ;)`) attach to the node they precede and print back. `$names` stay next to the resolved indices.
- Errors: `wat-syntax-error` with line and column; restarts `skip-field` and `use-value` (for an unknown identifier).
- `write-wasm` / `read-wasm`: standard `.wasm` octets, a stream or a file. `$names` go in the standard `name` section, comments in a `cl-stack.comments` custom section other runtimes ignore, so a saved module loads back with both. `module-binary-form` says what a save normalises (section order, implicit types).
- Binary errors: `wasm-binary-error` with the octet offset; a bad `name` or comments section offers `skip-section`.
- Validation (2.0 and the 3.0 slices, SIMD included): `validate-module` checks a module in the reference interpreter's order; `type-instructions` types a bare instruction sequence (results, the params it takes, whether its end is unreachable); `validate-fields` checks new or redefined fields against a module and re-checks the fields that use a redefinition whose type changed. Errors: `wasm-validation-error` with the field, its index, the instruction, a path and the expected and actual types; `skip-field` goes on with the next field, so a handler can collect every error.
  ```lisp
  (stack-wasm:type-instructions (stack-wasm:read-wat-input "i64.eqz i32.add"))
  ;; => results (i32), params (i32 i64), NIL: a function [i32 i64] -> [i32]
  ```
- Checked against all 90 `test/core/*.wast` files of the spec suite at `wg-2.0` (round trip, folded and flat; 581 malformed cases). Binary: 2656 modules compared with the `wat` crate (`wasm-tools parse`), 719 malformed binaries rejected. Validation: 1477 of 1477 `assert_invalid` modules refused with the spec's message, 1243 of 1243 valid modules pass (text and binary).
- Engine protocol (slice 4): `instantiate` a module with imports (host functions from `make-host-function`), `invoke` an export with Lisp values (results as a list; integers in, signed integers out; floats as `wasm-float` bit patterns, so NaN payloads survive on every Lisp), read and write memories, globals and tables. Traps are conditions under `wasm-trap`, one class per kind, signalled before the stack unwinds; link errors (`wasm-link-error`, restart `use-value`), host errors (`wasm-host-error`, cause kept), stack depth and fuel bounds. Engines report capabilities (`:fuel`, `:live-frames`, `:step`, `:redefine`, `:snapshot`, …); a missing one signals `wasm-not-supported`.
- Debugger protocol (slice 5; engines implement the operations, the protocol does the checks):
  - Calls: `wasm-call` (`call-engine`, `call-fuel`, `call-max-depth`, `call-depth`), `*current-call*`, `engine-calls`, `call-frames` (`:live-frames`).
  - Frames: `wasm-frame` (`frame-instance`, `frame-function`, `frame-func`, `frame-instruction`, `frame-path`, `frame-locals`, `frame-operands`, `frame-live-p`, …); `frame-local` by index or name (setf converts), `frame-local-names` / `-types`, `frame-description` (as a trap says where), `eval-in-frame` (WAT or nodes, typed with the frame's locals).
  - Stops: `wasm-stop` mixin (`wasm-stop-call`) on traps, host errors and breaks; `wasm-interrupted`; `wasm-break` (not an error): `wasm-stepped`, `wasm-breakpoint-reached`.
  - Restarts: `retry-instruction` (host functions too), `restart-frame`, `return-from-frame` (values converted), `step-into` / `-over` / `-out`; `control-error` without one.
  - Stepping, breakpoints, interrupt: `invoke :step t`, `step-call`, `wasm-breakpoint`, `add-breakpoint` / `remove-breakpoint` / `engine-breakpoints` (`:step`); `interrupt-call` (`:interrupt`).
  - Redefinition: `redefine-fields` on a live instance (`:redefine`): refuses imports, starts and type changes, validates, hands the engine a fresh merged module.
  - Type space (#18): `module-type-space`, the type section `write-wasm` writes; `read-wat-input :func` resolves local ids, `type-instructions :locals`.
- Snapshots (slice 6, `:snapshot`): `snapshot-instance` turns an idle instance into a standard 2.0 `wasm-module` holding its state (mutable globals as constants, memory and table sizes, contents as appended active segments, start dropped); `write-wasm` saves it and any runtime loads it. Engines add `segment-dropped-p`. A running call refuses (`wasm-call-running`); a value with no constant form signals `wasm-snapshot-value-error` (restart `use-null`).
- `wasm-protocol/conformance`: `run-wast` runs a spec `.wast` script against any engine and reports passed / total per kind of assertion with every failure; the `spectest` host module is built in; `spec-fixture-files` lists the frozen `wg-2.0` suite and (`:suite :wg-3.0`) the `wg-3.0` files of the slices done so far, shipped with the package. `assert_malformed` / `assert_invalid` need no engine: on `wg-2.0`, 1283 of 1283 and 1472 of 1472 pass; the 22 commands WebAssembly 3.0 changed are skipped with a reason (`spec-superseded-commands`).

Why: a WebAssembly session behind [repl-protocol](https://github.com/egao1980/repl-protocol), with an interpreter written in Lisp, so a trap stops with the stack live and a session saves as a plain `.wasm` file other runtimes load.

| System | What |
|--------|------|
| `wasm-protocol` | Module model, WAT reader and printer, binary reader and writer, validator, engine generic functions. |
| `wasm-protocol/conformance` | Runs spec `.wast` scripts against an engine; `spectest` host module. |

## License

MIT
