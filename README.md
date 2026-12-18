# wasm-protocol

WebAssembly modules as Common Lisp data, for [cl-stack](https://github.com/egao1980/cl-stack): a module model, the text format (WAT) with comments kept, the binary format, a validator, and the generic functions an engine implements. Nick: `stack-wasm`.

**Status: alpha, 0.3.0.** Slices 1 to 3 of [cl-stack#946](https://github.com/egao1980/cl-stack/issues/946) work: the module model, the WAT reader and printer (WebAssembly 2.0 core, no SIMD) with comments kept, the binary reader and writer, and the validator. The engine comes next. Brief: [docs/capabilities/wasm.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/wasm.md). Claude does most of the typing here, I steer.

```lisp
(let ((m (stack-wasm:read-wat ";;@think 1
(func $add (export \"add\") (param $a i32) (param $b i32) (result i32)
  (i32.add (local.get $a) (local.get $b)))")))
  (stack-wasm:write-wat m :style :flat)          ; :folded is the default
  (stack-wasm:wasm-equal m (stack-wasm:read-wat (stack-wasm:write-wat m))))  ; => T
```

- `read-wat`: a whole module or bare fields; `read-wat-input`: what a REPL sends (fields or instructions, against an existing module); `read-wast`: spec test scripts.
- Comments (`;;`, `(; ;)`) attach to the node they precede and print back. `$names` stay next to the resolved indices.
- Errors: `wat-syntax-error` with line and column; restarts `skip-field` and `use-value` (for an unknown identifier).
- `write-wasm` / `read-wasm`: standard `.wasm` octets, a stream or a file. `$names` go in the standard `name` section, comments in a `cl-stack.comments` custom section other runtimes ignore, so a saved module loads back with both. `module-binary-form` says what a save normalises (section order, implicit types).
- Binary errors: `wasm-binary-error` with the octet offset; a bad `name` or comments section offers `skip-section`.
- Validation (2.0, no SIMD): `validate-module` checks a module in the reference interpreter's order; `type-instructions` types a bare instruction sequence (results, the params it takes, whether its end is unreachable); `validate-fields` checks new or redefined fields against a module and re-checks the fields that use a redefinition whose type changed. Errors: `wasm-validation-error` with the field, its index, the instruction, a path and the expected and actual types; `skip-field` goes on with the next field, so a handler can collect every error.
  ```lisp
  (stack-wasm:type-instructions (stack-wasm:read-wat-input "i64.eqz i32.add"))
  ;; => results (i32), params (i32 i64), NIL: a function [i32 i64] -> [i32]
  ```
- Checked against all 90 `test/core/*.wast` files of the spec suite at `wg-2.0` (round trip, folded and flat; 581 malformed cases). Binary: 2656 modules compared with the `wat` crate (`wasm-tools parse`), 719 malformed binaries rejected. Validation: 1477 of 1477 `assert_invalid` modules refused with the spec's message, 1243 of 1243 valid modules pass (text and binary).

Why: a WebAssembly session behind [repl-protocol](https://github.com/egao1980/repl-protocol), with an interpreter written in Lisp, so a trap stops with the stack live and a session saves as a plain `.wasm` file other runtimes load.

| System | What |
|--------|------|
| `wasm-protocol` | Module model, WAT reader and printer, binary reader and writer, validator, engine generic functions. |

## License

MIT
