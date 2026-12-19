---
system: wasm-protocol
test-system: wasm-protocol/tests
brief: ../lane-cl-stack-wasm-forms/docs/capabilities/wasm.md
---

# WAT as Lisp forms (wasm-protocol#56)

Implement the brief's section "Slice 9: WAT as Lisp forms" in wasm-protocol
(epic cl-stack#946). A second front end onto the same model: WAT written as
Lisp lists, read and printed through the Lisp reader and printer, plus an
opt-in reader macro for exact literal WAT. WAT strings stay as they are.

- New exports: `read-wat-forms`, `wat` (macro), `wat-forms`, `wat-readtable`,
  `wat-reader-error` (a subtype of both `reader-error` and `wat-syntax-error`).
- `read-wat` and `read-wat-input` take a list as forms. `eval-in-frame` and
  `redefine-fields` take forms as well as a list of nodes (a list whose
  elements are all `wasm-node`s is nodes). `instantiate` takes a wasm-module,
  WAT text or forms.
- Forms in become the lexer's token tree and go through the existing parser,
  so every rule of the text reader (comments, abbreviations, ids, restarts)
  holds for forms unchanged. Nothing new in the model.
- Forms out: one list of top-level items, symbols interned in PACKAGE, floats
  as Lisp floats of the constant's width (exact), non-finite values as symbols.
- `#w` reads one parenthesised WAT group with the WAT lexer and returns it as
  a form; exact: number tokens that are not plain decimal stay symbols.
- No new dependencies; no third-party named-readtables.
- Keep the whole existing suite green. Version bump: minor, chosen at PR time.

Tests: `tests/forms.lisp`, `tests/forms-out.lisp`, `tests/wat-reader.lisp`
(with the fixture `tests/fixtures/forms/reader-file.wat-lisp`),
`tests/forms-spec.lisp` (wg-2.0: 2657 modules, 582 quote modules; wg-3.0: every
file), `tests/forms-engine.lisp`, `tests/forms-debug.lisp`.
