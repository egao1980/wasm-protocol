---
system: wasm-protocol
test-system: wasm-protocol/tests
brief: ../lane-cl-stack-wasm-wat/docs/capabilities/wasm.md
---

# Slice 1: module model, WAT reader and printer (wasm-protocol#1)

Implement the slice-1 section of the brief ("Slice 1: module model, WAT reader
and printer") in `wasm-protocol`, epic egao1980/cl-stack#946:

- The module model: the classes and readers in the brief's Model table,
  `make-idx`, `make-val-type`, `make-comment`, and `wasm-equal`.
- `read-wat`: WebAssembly 2.0 core text without SIMD, own lexer and parser
  (never the Lisp reader), folded and flat instructions, every abbreviation,
  identifiers resolved over the whole module and kept beside the indices,
  spec number and string syntax, comments attached as the brief says.
  Sources: string, character stream, UTF-8 octet vector, pathname.
- `read-wat-input`: a module, module fields or bare instructions, resolved
  against an optional `:module`.
- `write-wat`: `:folded` (default) and `:flat`, comments and names printed back.
- `read-wast`: the spec suite's `.wast` scripts (commands, actions, results,
  `binary` / `quote` modules kept as octets).
- Conditions `wasm-error`, `wat-syntax-error` (line, column, message),
  `wat-unknown-identifier`; restarts `skip-field` and `use-value`.
- Depend on `encoding-protocol` for UTF-8 (already in the .asd). No
  third-party dependencies. Must run on SBCL, CCL, ECL and ABCL: float
  constants are bit patterns, never host floats.

Done when `wasm-protocol/tests` passes: hand-written cases, the round trip
(folded and flat) over the 90 frozen spec fixtures in `tests/fixtures/spec/`,
and every `assert_malformed (module quote …)` there signalling
`wat-syntax-error`.

Not here: binary format, validation, execution, 3.0 syntax (#4). Keep the
model open for 3.0 as the brief's "3.0 ready" decision says.
