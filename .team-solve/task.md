---
system: wasm-protocol
test-system: wasm-protocol/tests
brief: ../lane-cl-stack-wasm-bin/docs/capabilities/wasm.md
---

# Slice 2: binary writer and reader, name and comments sections (wasm-protocol#2)

Implement the slice-2 section of the brief ("Slice 2: binary format, name
section, comments section") in `wasm-protocol`, epic egao1980/cl-stack#946:

- `write-wasm`: the WebAssembly 2.0 core binary format (no SIMD) from the
  model, canonical as the brief's "Writer encoding" says (minimal LEB128,
  section order, data count rule, local runs, block types, element and data
  flags, memarg, custom placement like the `wat` crate). Destinations: a fresh
  octet vector, a binary output stream, a pathname.
- The `name` section (subsections 0-9 and 12) and the `cl-stack.comments`
  custom section with the brief's byte layout; `:names` / `:comments` on both
  sides; kept opaque sections are written as is.
- `read-wasm`: strict 2.0 reader (everything the spec suite's binary
  `assert_malformed` cases reject), names and comments applied, unknown custom
  sections kept with their placement. Sources: any octet vector, a binary
  input stream, a pathname.
- `module-binary-form`: the normalisations of the brief's table (field order,
  implicit types appended per the spec text rule, type-use indices, block
  types, idx names, custom placement); never modifies its argument.
- Conditions `wasm-binary-error` (offset, message), `wasm-custom-section-error`
  (name) with restart and function `skip-section`, `wasm-encode-error` (node,
  message).
- LEB128 is written inside wasm-protocol for now (the stack has none).
  UTF-8 through `encoding-protocol` (already a dependency). No new
  dependencies, no `buffer-protocol`. Must run on SBCL, CCL, ECL and ABCL:
  float constants stay bit patterns, never host floats.

Done when `wasm-protocol/tests` passes: the hand-written binary cases, the
curated fixtures in `tests/fixtures/binary/` (octet-equal to the `wat` crate
except `normalised`, model-equal for all), every text and quote module of the
90 spec fixtures against `tests/fixtures/reference/` and through the round
trip (also with `:names nil :comments nil`), every non-malformed
`(module binary …)` read, every `assert_malformed (module binary …)`
signalling `wasm-binary-error`. Slice-1 tests keep passing.

Not here: validation (slice 3), 3.0 encodings and syntax (#4; keep the room the
brief's "3.0 room" row describes), moving LEB128 to `encoding-protocol`
(filed separately).
