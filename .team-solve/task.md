---
system: wasm-protocol
test-system: wasm-protocol/tests
---

# read-wat-input :redefine (wasm-protocol#12)

A REPL redefines a function that calls others: the new body must resolve
against the module, and `validate-fields :replaces` needs the
`((new . old) ...)` pairs. Today `read-wat-input` with `:module` refuses the
field with "duplicate func $name". Epic egao1980/cl-stack#946.

## Locked decisions (the contract)

- `read-wat-input source &key module redefine`. `redefine` defaults to NIL;
  without it nothing changes (the duplicate error stays).
- With `:redefine t` and a `:module`, a field of the input whose `$name` is
  already defined in the module, in the same index space, by a field of the
  same class (`func` for `func`, `global` for `global`, ...) redefines that
  field: no duplicate error, and it takes the old field's index. References
  to that name, in the field itself (recursion) and in the other input
  fields, resolve to the old index. Fields that redefine nothing are
  appended after the module's fields, as today; a redefinition adds no index.
- A name the module defines with a field of another class (an import of a
  func, redefined by a `func`) is still a duplicate (`wat-syntax-error`),
  because `validate-fields :replaces` needs the same class.
- A name defined twice in the input itself is still a duplicate.
- Values: object, kind, and a third value: for `:fields` read with
  `:redefine`, the alist `((new . old) ...)` in input order, NEW the field
  read, OLD the module's field, ready for `validate-fields :replaces`. NIL
  when there is no redefinition, without `:redefine`, without a module, and
  for `:module` and `:instructions` input.
- The module is not modified.

The docstring of `read-wat-input` says all of this. README: one line on
`:redefine` next to `read-wat-input`.

Done when `wasm-protocol/tests` passes, including the new
`tests/redefine.lisp` (7 tests); every earlier test keeps passing. Portable
CL (SBCL, CCL, ECL, ABCL). No new dependencies. Do not bump the `.asd`
version (the release step does it: 0.4.1). Only `src/parser.lisp`,
`src/package.lisp` (if needed) and `README.md` change.
