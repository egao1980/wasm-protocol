---
system: wasm-protocol
test-system: wasm-protocol/tests
brief: ../lane-cl-stack-wasm-3/docs/capabilities/wasm.md
---

# WebAssembly 3.0, slice 4: exceptions (wasm-protocol#33)

Implement the brief's section "WebAssembly 3.0, slice 4: exceptions" in
wasm-protocol (part of #4, epic cl-stack#946):

- Model: field class `tag` (`tag-name`, `tag-type-use`), `module-tags`;
  imports and exports of kind `:tag` (an imported tag's description is a `tag`
  node, as for the other kinds, so its `$name` survives); heap type `:exn`.
  Instructions `throw` (tag-idx), `throw_ref`, `try_table` (args: one list of
  catch clauses `(:catch t l)`, `(:catch_ref t l)`, `(:catch_all l)`,
  `(:catch_all_ref l)`). New symbols exported.
- WAT reader and printer: `tag` fields, imports, exports; `exnref`,
  `(ref null? exn)`; `throw`, `throw_ref`, `try_table` flat and folded.
  Legacy `try` / `catch` / `delegate` / `rethrow` stay malformed.
- Binary reader and writer: tag section 13 (between memory and global), import
  / export kind 0x04, `exnref` 0x69, opcodes 0x08 0x0A 0x1F and catch
  encodings 0x00-0x03; name section subsection 11 (tag names, imports first).
- Validator: `"non-empty tag result type"`, `"unknown tag"`, throw / throw_ref
  typing and unreachable, try_table catch label typing.
- Engine protocol: `wasm-exception` (under `wasm-error`, not a trap; readers
  `wasm-exception-object` / `-tag` / `-values`, report "uncaught exception
  ..."), `tag-extern` (`extern-kind` `:tag`), `make-host-tag`,
  `exception-object` / `make-exception-object` / `exception-object-tag` /
  `exception-object-values`, `throw-exception`; exnref values in
  `to-wasm-value`; host functions pass `wasm-exception` through unwrapped.
- `.wast`: `assert_exception` (kind `:assert-exception`); the conformance
  runner passes it when the action signals `wasm-exception`.

Acceptance: `tests/spec-3.lisp` over the 87 frozen wg-3.0 files (6 new;
`exceptions/tag.wast` is not among them, it needs slice 6's rec groups),
`tests/exceptions.lisp`, the new engine-tests (`exception-condition`,
`host-tags`, `exception-objects`, `throw-exception-from-lisp`,
`exceptions-pass-through-host-functions`, `runner-assert-exception`), the
counts in `tests/engine-runner-3.lisp` / `tests/engine-runner-spec.lisp`.
Every existing test stays green.

Do not edit `tests/` (fixtures included), this file or the brief. Version bump
to 0.11.0 in the .asd and the README status line are part of the work.
Lisp files: lisp-mcp edits only (mcp__lisp-code__*), live image through
mcp__lisp-image__* with a connection named after your step; disconnect it
(kill) when you finish.
