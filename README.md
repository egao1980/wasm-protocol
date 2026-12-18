# wasm-protocol

WebAssembly modules as Common Lisp data, for [cl-stack](https://github.com/egao1980/cl-stack): a module model, the text format (WAT) with comments kept, the binary format, a validator, and the generic functions an engine implements. Nick: `stack-wasm`.

**Status: nothing works yet.** This is the first commit; the plan is in [cl-stack#946](https://github.com/egao1980/cl-stack/issues/946). Claude does most of the typing here, I steer.

Why: a WebAssembly session behind [repl-protocol](https://github.com/egao1980/repl-protocol), with an interpreter written in Lisp, so a trap stops with the stack live and a session saves as a plain `.wasm` file other runtimes load.

| System | What |
|--------|------|
| `wasm-protocol` | Module model, WAT reader and printer, binary reader and writer, validator, engine generic functions. |

## License

MIT
