---
system: wasm-protocol
test-system: wasm-protocol/tests
brief: ../lane-cl-stack-wasm-3/docs/capabilities/wasm.md
---

# Canonical type identity (wasm-protocol#45), release 0.14.0

Implement the brief's section "Canonical type identity (wasm-protocol
0.14.0)" in wasm-protocol (WebAssembly 3.0 epic cl-stack#946). The protocol
owns type equivalence; engines (wasm-backend-lisp#12) use it for casts,
`call_indirect` and import matching, and keep no private copy.

- Exports: `canonical-type` (opaque, interned, EQ-comparable) with
  `canonical-type-kind` (`:func` / `:struct` / `:array`),
  `canonical-type-final`, `canonical-type-supertype`, `canonical-type-depth`;
  `module-type-identities` (a fresh simple vector, index-aligned with
  `module-type-space`; CONTEXT a module or a type-def vector);
  `func-type-identity` (singleton final group; optional context);
  `canonical-subtype-p` (constant time); `canonical-heap-type`;
  `heap-type-subtype-p` (keywords and identities, bottom types included);
  generic `extern-type-identity` (NIL default; methods on the protocol's
  `host-function` and on its host tags from `make-host-tag`); generic
  `value-type-identity` (NIL default); `ref-value-matches-p` (a non-null Lisp
  value against a keyword or identity heap type: identities, i31 values, host
  objects as `:extern` / `:any`).
- A reference out of range (or forward, outside its group): wasm-validation-error
  "unknown type"; nothing is interned.
- Interning is process-global and thread-safe under a `concurrency-protocol`
  lock (new dependency, 0.2.0); linear in a group's size, no tree walk across
  modules (#41). The table only grows; a weak table is a follow-up issue.
- The protocol's validator and linker switch to identities. Linking compares
  identities when both sides have one (inline import types included, function
  and tag imports); a side without one keeps the structural comparison.

Acceptance: `tests/type-identity.lisp` (identity-across-modules,
identity-finality, identity-subtyping, identity-heap-lattice,
identity-host-function, identity-host-tag, identity-ref-values,
identity-no-blowup, identity-linking, identity-threads, identity-errors) plus
every existing test of `wasm-protocol/tests` green.

Package note: the new names are not exported before this release. The tests
read them unqualified in `wasm-protocol/tests`, as `tests/gc.lisp` read the
0.13.0 names; export them all from `src/package.lisp`. The test file defines
methods on `extern-type-identity` and `value-type-identity` for its stub
engine's externs and objects: both must be exported generics.

Do not edit `tests/` (fixtures included), this file or the brief. Version
0.14.0 in the .asd (done in the contract) and the README status line are part
of the work. Lisp files: lisp-mcp edits only (mcp__lisp-code__*), live image
through mcp__lisp-image__* with a connection named after your step; disconnect
it (kill) when you finish.
