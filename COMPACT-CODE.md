# Direct binary decoding and validation

In wasm-protocol 0.19.0, (read-wasm source :compact t) reads function bodies directly into compact, position-addressable storage. The default remains the original tree. Preserve all existing source kinds, section and feature checks, flags, diagnostics, offsets, names, comments, label references, byte order, type identity, custom sections and restarts. Never disable validation. Keep constant expressions, segments and other non-function fields compatible. No new dependencies.

## Code access

Export these generic functions for the runtime. Names are in wasm-protocol, nickname stack-wasm.

- (func-code func) returns the ordinary body list by default. A compact function returns its opaque sequence directly. NIL may denote an empty sequence.
- (code-length code) is the number of positions in this sequence, excluding nested arms.
- (code-values code position) returns nine values, in order, for a valid zero-based position. These are the opcode keyword, the ordinary argument list, the block type, the nested body sequence, the else sequence, the label, comments, trailing comments and else trailing comments. Empty attributes may be NIL. Use the public instruction readers' conventions. Support ordinary list bodies for inspection too. Consumers treat storage as immutable. Recursive bodies can be traversed using the same generic functions.

All validation of defined functions including the type prepass and dependent-field checks must honor these accessors, including for external methods on FUNC subclasses and opaque code sequences provided by a backend. Keep ordinary lists efficient. No reconstruction of instruction objects or body lists to validate compact code. One reusable cursor per nesting level or equivalent is fine. Reuse existing validation rules and original error ordering. Invalid input must expose a stable, ordinary offending instruction where one is reported, with the original path, index, expected and actual types. Never allow a transient cursor to escape.

## Invariants

Do not build instruction nodes, an instruction list per body, or a parallel tree of instruction records to decode compact function code. Avoid retaining an object or linked argument list per position for common scalar operations. Accommodate late name and comment fixups. Minimize index fixup allocations on large binaries. A caller explicitly using func-body, write-wasm, printing, inspection or a validation error may materialize ordinary instructions on demand. Re-encoding must equal the standard reader's output. No retained expansions. Avoid duplicate opcode tables, a new decoder, a separate validator, benchmark shortcuts and global mutable mode flags. No timing thresholds.

The downstream wasm-backend-lisp 0.20.0 integration will specialize these generics for its existing packed arms and use (wasm-backend-lisp:compact-module (stack-wasm:read-wasm source :compact t)) for compact execution. It will adapt code by position without expanding instructions. Keep the existing backend API, fuel, control flow, saved exports, live redefinition, stepping and snapshots. This repository implements only the protocol side.
