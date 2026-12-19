---
system: wasm-protocol
test-system: wasm-protocol/tests
brief: ../lane-cl-stack-wasm-3/docs/capabilities/wasm.md
---

# WebAssembly 3.0, slice 5: SIMD (wasm-protocol#34)

Implement the brief's section "WebAssembly 3.0, slice 5: SIMD" in
wasm-protocol (part of #4, epic cl-stack#946): fixed-width 128-bit SIMD and
relaxed SIMD.

- Model: number type `v128` (`num-type-kind` `:v128`, designator `:v128`).
  `v128.const` args `(bits)`: one unsigned integer, lane 0 in the low bits.
  Every SIMD instruction under the spec's name as a keyword
  (`:i8x16.add`, `:v128.load32_lane`, `:f32x4.relaxed_madd`, ...);
  `extract_lane` / `replace_lane` args `(lane)`, `i8x16.shuffle` args
  `(lanes)` (16 integers), memory ops `(memarg)`, lane loads / stores
  `(memarg lane)`.
- WAT reader and printer: `v128.const` in every shape with the spec's lane
  literal rules; the printer writes `v128.const i32x4` with four unsigned hex
  lanes (bits kept, shape not); lanes, shuffles, memargs as the spec.
- Binary reader and writer: prefix 0xFD + u32 opcode (relaxed 0x100-0x113),
  16-byte `v128.const` and shuffle immediates, lane byte, value type 0x7B.
- Validator: the spec's typing of every SIMD instruction; "invalid lane
  index"; "alignment must not be larger than natural" by lane / access size;
  v128 in params, results, locals, globals, blocks, `select` (typed or not).
- Engine protocol: `to-wasm-value` for `:v128` (0 ... 2^128-1 out; in also
  down to -2^127, taken modulo 2^128; anything else `wasm-value-error`
  "type mismatch"); `wasm-value-equal` by `=`; host functions take and give
  v128 the same way.
- `.wast` and the conformance runner: `v128.const` in actions and results;
  `nan:canonical` / `nan:arithmetic` lanes in float-shaped results, checked
  lane by lane; `(either result...)` in `assert_return` passes when any
  alternative matches.

Acceptance: `tests/spec-3.lisp` over the 153 frozen wg-3.0 files (66 new:
`simd/*.wast` 59, `relaxed-simd/*.wast` 7; none needs GC), `tests/simd.lisp`,
the new engine-tests (`v128-values-convert`, `v128-value-equality`,
`v128-pass-through`, `runner-v128-lane-patterns-and-either`), the counts in
`tests/engine-runner-3.lisp` / `tests/engine-runner-spec.lisp`. No wg-2.0
command is superseded. Every existing test stays green.

Do not edit `tests/` (fixtures included), this file or the brief. Version bump
to 0.12.0 in the .asd and the README status line are part of the work.
Lisp files: lisp-mcp edits only (mcp__lisp-code__*), live image through
mcp__lisp-image__* with a connection named after your step; disconnect it
(kill) when you finish.
