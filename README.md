# wasm-protocol

WebAssembly modules as Common Lisp data, for [cl-stack](https://github.com/egao1980/cl-stack): a module model, the text format (WAT) with comments kept, the binary format, a validator, and the generic functions an engine implements. Nick: `stack-wasm`.

**Status: alpha, 0.1.0.** Slice 1 of [cl-stack#946](https://github.com/egao1980/cl-stack/issues/946) works: the module model and the WAT reader and printer (WebAssembly 2.0 core text, no SIMD), comments kept. Binary format, validator and engine come next. Brief: [docs/capabilities/wasm.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/wasm.md). Claude does most of the typing here, I steer.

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
- Checked against all 90 `test/core/*.wast` files of the spec suite at `wg-2.0` (round trip, folded and flat; 581 malformed cases).

Why: a WebAssembly session behind [repl-protocol](https://github.com/egao1980/repl-protocol), with an interpreter written in Lisp, so a trap stops with the stack live and a session saves as a plain `.wasm` file other runtimes load.

| System | What |
|--------|------|
| `wasm-protocol` | Module model, WAT reader and printer, binary reader and writer, validator, engine generic functions. |

## License

MIT
