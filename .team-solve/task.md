---
system: wasm-protocol
test-system: wasm-protocol/tests
brief: ../lane-cl-stack-wasm-3/docs/capabilities/wasm.md
---

# WebAssembly 3.0, slice 6: garbage collection (wasm-protocol#35)

Implement the brief's section "WebAssembly 3.0, slice 6: garbage collection"
in wasm-protocol (part of #4, epic cl-stack#946): structs, arrays, i31,
recursive types, subtyping, casts. The interpreter side is
wasm-backend-lisp#12, not this task.

- Model: `struct-type` (`struct-type-fields`), `array-type`
  (`array-type-field`), `field-type` (`field-type-name`, `field-type-storage`:
  a val-type or `:i8` / `:i16`, `field-type-mutable`); `type-def-final`,
  `type-def-supertypes` (at most one idx); field class `rec-group`
  (`rec-group-types`); `module-types` flattens rec groups, `module-fields` keeps
  the `rec-group` node. Heap types `:any :eq :i31 :struct :array :none :nofunc
  :noextern :noexn` besides `:func :extern :exn` and type indices.
- WAT reader and printer: struct / array / sub / rec type definitions,
  `(field t1 t2 ...)` and named fields (duplicates malformed), the shorthands
  `anyref eqref i31ref structref arrayref nullref nullfuncref nullexternref
  nullexnref` (read and printed), every GC instruction in flat and folded form
  with the args the brief lists (a field idx keeps its `$name`).
- Binary reader and writer: 0x4E rec group, 0x50 sub, 0x4F sub final, 0x5F
  struct, 0x5E array, storage 0x78 / 0x77, the abstract heap type bytes, the
  0xFB instructions; byte for byte as the wat crate (a final type with no
  supertypes and a singleton group are written bare). Name section subsection
  10 (field names), read back onto `field-type-name`.
- Validator: iso-recursive type equivalence, subtyping (declared supertypes,
  finality, field storage and mutability, abstract heap hierarchy), casts within
  a hierarchy, packed access, mutability, defaultable types, constant
  expressions (`struct.new*`, `array.new`, `array.new_default`,
  `array.new_fixed`, `ref.i31`, `any.convert_extern`, `extern.convert_any`,
  extended i32 / i64 add / sub / mul; not `array.new_data` / `array.new_elem`).
  Messages as the reference interpreter: "type mismatch", "unknown type",
  "sub type N has final super type M", "sub type N does not match super type M",
  "field is packed" / "field is unpacked", "array is packed" / "array is
  unpacked", "field is immutable", "array is immutable", "field type is not
  defaultable", "array type is not defaultable", "array types do not match",
  "array type is not numeric or vector", "unknown field N", "constant
  expression required".
- Engine protocol: classes `gc-struct`, `gc-array`, `i31`; `make-i31`,
  `i31-value`, `gc-struct-type`, `gc-struct-field` and setf, `gc-array-type`,
  `gc-array-length`, `gc-array-element` and setf (exported, generic: the
  engine implements struct and array objects); `to-wasm-value` for the GC
  reference types (an i31 for any / eq / i31; any host object for anyref; only
  :null for none / nofunc / noextern); traps `wasm-cast-failure` ("cast
  failure", under `wasm-trap`) and `wasm-array-out-of-bounds` ("out of bounds
  array access", under `wasm-out-of-bounds`); import matching with the full
  subtyping.
- `.wast` and the conformance runner: `(ref.host N)` arguments and results (the
  host object N, the same Lisp object as `(ref.extern N)`), result patterns
  `(ref.i31)`, `(ref.struct)`, `(ref.array)`, `(ref.eq)`, `(ref.extern)` with
  no number (any non-null externref).

Acceptance: `tests/spec-3.lisp` over the 175 frozen wg-3.0 files (22 new:
`gc/*.wast` 17, `type-canon`, `type-equivalence`, `type-rec`,
`exceptions/tag`, `ref_null`), `tests/gc.lisp`, the new engine-tests
(`gc-object-protocol`, `i31-objects`, `gc-values-convert`, `gc-trap-classes`,
`spec-3-trap-texts-are-message-prefixes`,
`runner-gc-patterns-and-host-references`), the counts in
`tests/engine-runner-3.lisp` / `tests/engine-runner-spec.lisp`. No wg-2.0
command is superseded (candidates are listed for the coordinator; none is
needed by a slice 6 file). Every existing test stays green.

Do not edit `tests/` (fixtures included), this file or the brief. Version bump
to 0.13.0 in the .asd and the README status line are part of the work.
Lisp files: lisp-mcp edits only (mcp__lisp-code__*), live image through
mcp__lisp-image__* with a connection named after your step; disconnect it
(kill) when you finish.
