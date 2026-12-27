# wasm-protocol

WebAssembly modules as Common Lisp data. You can read the text format (WAT) into Lisp objects, print it back, read and write `.wasm` binaries, and check a module the way a WebAssembly runtime would before running it.

It also defines the generic functions a WebAssembly engine implements: instantiate a module, call its functions, read its memory, and stop in a debugger when something goes wrong. This package does not run code itself. The engine is [wasm-backend-lisp](https://github.com/egao1980/wasm-backend-lisp), an interpreter written in Lisp.

## Read large binaries

Version 0.21.0 decodes functions into immutable compact sequences when you pass `:compact t`. The Lisp backend can execute the same arrays directly. The default reader still returns ordinary instruction lists. During instantiation the type assignment pass reads block signatures and indirect calls directly, without allocating argument lists for scalar instructions. See the [allocation measurements](https://github.com/egao1980/cl-stack-demos/tree/main/harness/wasm#allocation-by-phase).

```lisp
(let* ((module (stack-wasm:read-wasm #p"app.wasm" :compact t))
       (function (first (stack-wasm:module-funcs module))))
  (stack-wasm:validate-module module)
  (when function
    (let ((body (stack-wasm:func-code function)))
      (dotimes (i (stack-wasm:code-length body))
        (format t "~D  ~A~%" i (stack-wasm:code-values body i))))))
```

Validation uses the same rules and error paths for both formats. It reads compact code by position and materializes the offending instruction on error. The public `func-body` reader still returns a list on demand. Initializers and segment expressions retain their usual representation. Treat code and its operands as read-only. Compact instructions can share memory operands within a module. See [code access and invariants](COMPACT-CODE.md) for nested sequences and [the executable comparison](https://github.com/egao1980/cl-stack-demos/tree/main/harness/wasm#shared-compact-code) for CPython and Brotli.

For engine authors, `pack-code` accepts an ordinary instruction list or a sequence implementing the code access protocol. An existing compact arm is returned unchanged. Read `compact-arm-tags` and `compact-arm-operands` only on nonempty arms. Use `compact-opcodes` from the loaded version to resolve the tag IDs. Save portable binaries with `write-wasm`, since the numeric IDs are local to that protocol version.

## Why it exists

I want a WebAssembly session that behaves like a Lisp image. When a function fails, the call stops with its stack still there, I fix the function and carry on. When I'm done, the session saves as a plain `.wasm` file any runtime can load.

There are three pieces:

| Repo | What it is |
|------|------------|
| **wasm-protocol** (this one) | Modules as Lisp data: WAT and `.wasm` in and out, validation, the engine and debugger interface. |
| [wasm-backend-lisp](https://github.com/egao1980/wasm-backend-lisp) | The interpreter. It keeps the call stack as plain data, so a trap stops in a live debugger and functions can be redefined mid-call. |
| [repl-backend-wasm](https://github.com/egao1980/repl-backend-wasm) | A REPL where you type annotated WAT: definitions add to a live module, bare instructions run. |

The goal behind all three is [cl-stack-micro](https://github.com/egao1980/cl-stack-micro#wat-mode), an LLM harness. In its WAT mode the model's replies are WAT, run in that REPL.

## Status

Alpha. Most of the code is written by AI agents (Claude) under my direction, and I review and steer. Expect API changes.

What is covered, in text, binary and validation:

- WebAssembly 3.0 core, all of it. It is checked against all 258 files of the official spec test suite (`wg-3.0`): every module reads, prints and reads back, every malformed and invalid case is refused with the spec's message. That includes extended constant expressions (`(global i32 (i32.add (global.get $base) (i32.const 8)))`), annotations (`(@a ...)`, read and dropped) and quoted identifiers (`$"a b"`).
- The 90 files of the 2.0 suite (`wg-2.0`) still pass, minus 41 commands whose meaning 3.0 changed; the runner lists each one with its reason.

The interpreter, [wasm-backend-lisp](https://github.com/egao1980/wasm-backend-lisp), runs both suites.

Not yet: nothing in the 3.0 core spec. Proposals after 3.0 (threads, stack switching, wide arithmetic, custom page sizes) are not started.

## Install

The package is published to the cl-stack registry. Name it in your system's `:depends-on` and run `cl-repo sync` in the project; `cl-repo install wasm-protocol` pulls it outside a project. Then:

```lisp
(asdf:load-system "wasm-protocol")
```

The package is `wasm-protocol`, nickname `stack-wasm`. The examples below use the nickname.

## A first example

WAT is the text form of WebAssembly: s-expressions, so it reads naturally to a Lisp programmer. `read-wat` turns it into a module object. Comments are kept with the node they precede.

```lisp
(defvar *m* (stack-wasm:read-wat "(module
  ;; adds two numbers
  (func $add (export \"add\") (param $a i32) (param $b i32) (result i32)
    (i32.add (local.get $a) (local.get $b))))"))
```

`write-wat` prints it back. The default style is folded (nested expressions); `:flat` gives one instruction per line. The inline export becomes its own field.

```lisp
(princ (stack-wasm:write-wat *m* :style :flat))
```

```wat
(module
  ;; adds two numbers
  (func $add (param $a i32) (param $b i32) (result i32)
    local.get $a
    local.get $b
    i32.add
  )
  (export "add" (func $add))
)
```

`validate-module` checks it the way a runtime does before running it. It returns the module, or signals an error.

```lisp
(stack-wasm:validate-module *m*)   ; => #<WASM-PROTOCOL:WASM-MODULE {…}>
```

## Read and write `.wasm`

`write-wasm` gives the standard binary. With no `:stream` it returns the octets; with a pathname it writes the file. `$names` go into the standard `name` section and comments into a custom section that other runtimes skip, so both come back when you read the file again.

```lisp
(stack-wasm:write-wasm *m* :stream #p"add.wasm")
(princ (stack-wasm:write-wat (stack-wasm:read-wasm #p"add.wasm")))
```

```wat
(module
  (type (func (param i32) (param i32) (result i32)))
  ;; adds two numbers
  (func $add (type 0) (param $a i32) (param $b i32) (result i32)
    (i32.add
      (local.get $a)
      (local.get $b)
    )
  )
  (export "add" (func $add))
)
```

The binary format needs an explicit type section, so the module that comes back has one. `module-binary-form` gives that same form of the original, and the two compare equal:

```lisp
(stack-wasm:wasm-equal (stack-wasm:read-wasm (stack-wasm:write-wasm *m*))
                       (stack-wasm:module-binary-form *m*))   ; => T
```

The file runs anywhere. With Node: `WebAssembly.instantiate(fs.readFileSync("add.wasm"))`, then `exports.add(2, 3)` gives `5`.

## Errors and restarts

Errors are Lisp conditions, and most come with a restart: a named way to carry on that a handler can pick. Malformed text gives `wat-syntax-error` with the line and column:

```lisp
(handler-case (stack-wasm:read-wat "(module
  (func $f (result i32)
    (i32.const 1)
  ")
  (stack-wasm:wat-syntax-error (e) (princ-to-string e)))
;; => "WAT syntax error at line 2, column 3: unclosed parenthesis"
```

An unknown name offers `use-value`. Here a typo `$ad` is fixed by pointing it at function 0:

```lisp
(handler-bind ((stack-wasm:wat-syntax-error
                 (lambda (e)
                   (format t "~a~%" e)
                   (invoke-restart 'use-value 0))))
  (stack-wasm:read-wat "(module
  (func $add (param i32 i32) (result i32) (i32.add (local.get 0) (local.get 1)))
  (func $twice (param i32) (result i32) (call $ad (local.get 0) (local.get 0))))"))
;; prints: WAT syntax error at line 3, column 47: unknown func $ad
;; the module comes back with `call $add` in $twice
```

A validation error names the function, the instruction and the types. The `skip-field` restart goes on with the next field, so a handler can collect every error in one pass:

```lisp
(let ((errors '()))
  (handler-bind ((stack-wasm:wasm-validation-error
                   (lambda (e)
                     (push (princ-to-string e) errors)
                     (invoke-restart 'stack-wasm:skip-field))))
    (stack-wasm:validate-module (stack-wasm:read-wat "(module
  (func $one (result i32) (i64.const 1))
  (func $two (result i32) (i32.const 2))
  (func $three (result i32) (call $two) (f32.const 3)))")))
  (nreverse errors))
;; => ("func 0 $one (body 1): type mismatch: expected [i32], got [i64]"
;;     "func 2 $three (body 2): type mismatch: expected [i32], got [i32 f32]")
```

## REPL input

A REPL sends pieces of a module: a new function, or a few bare instructions. `read-wat-input` reads those against an existing module, and `type-instructions` works out what a bare sequence needs and gives. Here `i64.eqz i32.add` takes an `i32` and an `i64` and leaves one `i32`:

```lisp
(multiple-value-bind (results params)
    (stack-wasm:type-instructions (stack-wasm:read-wat-input "i64.eqz i32.add"))
  (list (mapcar #'stack-wasm:num-type-kind results)
        (mapcar #'stack-wasm:num-type-kind params)))
;; => ((:I32) (:I32 :I64))
```

`split-wat-input` cuts mixed input into its top-level items, and `read-wat-input … :redefine t` reads a field that replaces one of the same name. [repl-backend-wasm](https://github.com/egao1980/repl-backend-wasm) is built on these.

## Write WAT as Lisp forms

WAT is already s-expressions, so it can be written as Lisp lists instead of a string. Symbols stand for WAT words by name (`i32.add`, `$sum`, `offset=4`), Lisp strings are WAT strings, numbers are numbers, and `(:comment "…")` is a comment. Build the forms with backquote and Lisp values go in without `format`. The `wat` macro reads them:

```lisp
(stack-wasm:wat `(module
                   ,@(loop for i below 3
                           collect `(func (export ,(format nil "sq~D" i)) (result i32)
                                      (:comment ,(format nil " ~D squared" i))
                                      (i32.const ,(* i i))))))
```

`write-wat` of that module:

```wat
(module
  (func (result i32)
    ;; 0 squared
    (i32.const 0)
  )
  (export "sq0" (func 0))
  ...
```

`read-wat-forms` is the function under `wat`; `read-wat`, `read-wat-input`, `instantiate`, `eval-in-frame` and `redefine-fields` take forms wherever they take text. `wat-forms` goes the other way, and the Lisp printer and reader carry the result. An id that needs its case is `(:id "Add")`; floats come out as Lisp floats of the right width; bytes that are not text as a vector:

```lisp
(let ((*print-case* :downcase))
  (prin1 (stack-wasm:wat-forms (stack-wasm:read-wat "(module
  (func $Add (param $x f32) (result f32) ;; one and a half more
    (f32.add (local.get $x) (f32.const 1.5)))
  (memory 1) (data (i32.const 0) \"hi\\00\"))"))))
;; ((module
;;   (func (:id "Add") (param $x f32) (result f32)
;;    (:comment " one and a half more") (f32.add (local.get $x) (f32.const 1.5)))
;;   (memory 1) (data (memory 0) (offset (i32.const 0)) #(104 105 0))))
```

For WAT exactly as written (comments, case-sensitive ids, WAT number syntax) there is an opt-in reader macro. `wat-readtable` returns a new readtable with `#w`; nothing changes until you use it, e.g. with `(eval-when (:compile-toplevel :load-toplevel :execute) (setf *readtable* (stack-wasm:wat-readtable)))` at the top of a file:

```lisp
#w(func $Add (param $X i32) (result i32) ;; kept
    (i32.add (local.get $X) (i32.const 0x2a)))
;; reads as
;; (FUNC (:ID "Add") (PARAM (:ID "X") I32) (RESULT I32) (:COMMENT " kept")
;;  (I32.ADD (LOCAL.GET (:ID "X")) (I32.CONST |0X2A|)))
```

`define-wat-macro` adds a macro over these forms: a group headed by its name is replaced by what the body returns, one item or a list of items spliced in. The name must not be a WAT word, and WAT text never calls a macro:

```lisp
(stack-wasm:define-wat-macro repeated ((var from below) &body items)
  (loop for i from from below below append (subst i var items)))

(stack-wasm:wat (module (repeated (n 0 3) (global i32 (i32.const n)))))
;; three globals: 0, 1, 2
```

`wat-macroexpand` shows what a call stands for.

## Same type, two modules

When two modules define the same type, linking and casts treat them as one. `module-type-identities` gives each type of a module an interned identity, so equal types are `EQ` across modules, engines and threads:

```lisp
(let ((a (stack-wasm:read-wat "(module (type $point (struct (field i32) (field i32))))"))
      (b (stack-wasm:read-wat "(module (type $p (struct (field i32) (field i32))))")))
  (eq (aref (stack-wasm:module-type-identities a) 0)
      (aref (stack-wasm:module-type-identities b) 0)))
;; => T
```

## Run the spec tests on an engine

`wasm-protocol/conformance` runs official `.wast` spec scripts against any engine. The frozen spec suites ship with the package.

```lisp
(asdf:load-system "wasm-protocol/conformance")
(asdf:load-system "wasm-backend-lisp")

(let ((file (find "i32.wast" (wasm-protocol/conformance:spec-fixture-files)
                  :key #'file-namestring :test #'string=)))
  (wasm-protocol/conformance:wast-report-summary
   (wasm-protocol/conformance:run-wast file (make-instance 'wasm-backend-lisp:lisp-engine))))
;; => "i32.wast: module 1/1, assert_return 364/364, assert_trap 10/10, assert_invalid 83/83, assert_malformed 2/2"
```

`(spec-fixture-files)` lists the 90 `wg-2.0` files, `(spec-fixture-files :suite :wg-3.0)` the 258 `wg-3.0` files (the whole 3.0 core suite). `run-wast-files` runs a list of them.

## Reference

Short lists by task. The full contract, with every accessor and the exact rules, is the brief: [cl-stack `docs/capabilities/wasm.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/wasm.md).

### Text, binary, validation

| Function | What it does |
|----------|--------------|
| `read-wat` | A whole module, or bare fields, from WAT text. |
| `write-wat` | Print a module, node or type as WAT, `:style :folded` (default), `:flat`, or `:source`: folded the way it was typed. `:module` lets instructions outside it fold (`struct.new`, `call`). |
| `read-wat-input` | REPL input (fields or instructions) against an existing module. |
| `split-wat-input` | The top-level items of REPL input as `(kind start end)`. |
| `read-wat-forms`, `wat` | WAT written as Lisp forms: a function and a macro. |
| `define-wat-macro`, `wat-macroexpand` | Lisp macros over WAT forms. |
| `node-position` | Line and column a field or instruction was read from. A validation error's report names them too. |
| `wat-forms` | A module, node or instructions as Lisp forms that read back equal. |
| `wat-readtable` | A new readtable with `#w`: exact literal WAT in Lisp source. |
| `read-wast` | A `.wast` spec test script. |
| `read-wasm` / `write-wasm` | The binary format: octets, a stream or a file. |
| `module-binary-form` | What a module looks like after a save and load. |
| `wasm-equal` | Structural equality of modules and nodes. |
| `module-index-space` | The nodes of one index space (`:func`, `:global`, `:type`, …) as a vector, imports first, and how many are imports. |
| `validate-module` | Check a whole module. |
| `validate-fields` | Check new or redefined fields against a module. |
| `type-instructions` | The types a bare instruction sequence takes and gives. |
| `module-type-identities`, `func-type-identity` | Interned identities of types: the same type in two modules is `EQ`. |
| `canonical-subtype-p`, `heap-type-subtype-p` | Subtyping between types, by identity. |

### Engines

An engine is any class that implements these. [wasm-backend-lisp](https://github.com/egao1980/wasm-backend-lisp) is the one that exists.

| Function | What it does |
|----------|--------------|
| `instantiate` | Make a running instance of a module, with imports. |
| `make-host-function` | A Lisp function a module can import. |
| `invoke` | Call an exported function with Lisp values; results come back as a list. `:fuel` and `:max-depth` bound the call; `:on-start` gets the running call before its first instruction. |
| `to-wasm-value`, `to-wasm-values` | One Lisp value, or a list with its count checked, converted to wasm types. |
| `instance-export`, `instance-exports` | Look up what an instance exports. |
| `global-value`, `memory-read`, `memory-write`, `memory-grow`, `table-ref`, `table-grow` | Read and change an instance's state from Lisp. |
| `engine-capabilities` | What the engine can do: `:fuel`, `:live-frames`, `:step`, `:interrupt`, `:redefine`, `:snapshot`. |
| `snapshot-instance` | An idle instance as a plain module holding its current state, ready for `write-wasm`. |
| `value-constant` | A value as the constant instructions that build it (`i32.const`, `ref.func`, `struct.new` over a tree), or NIL when it has none. |

`read-wasm`, `write-wasm`, `validate-module`, `instantiate` and `snapshot-instance` each open a [telemetry-protocol](https://github.com/egao1980/telemetry-protocol) span: `wasm.read`, `wasm.write`, `wasm.validate`, `wasm.instantiate`, `wasm.snapshot`. Without a telemetry backend they do nothing.

Fuel is a budget of instructions: a call that runs out stops with `wasm-fuel-exhausted`.

### Debugger

A trap is WebAssembly's runtime error (divide by zero, out-of-bounds memory). The engine signals it as a Lisp condition before the stack unwinds, so a handler sees the live call.

| Function | What it does |
|----------|--------------|
| `call-frames` | The frames of a stopped call, innermost first. |
| `frame-description`, `frame-locals`, `frame-local`, `frame-operands` | Where a frame is and what it holds. |
| `eval-in-frame` | Run WAT in a frame, with its locals. |
| `redefine-fields` | Replace or add functions and globals on a live instance. |
| `step-call`, `invoke … :step t` | Run a call one instruction at a time. |
| `add-breakpoint`, `remove-breakpoint` | Stop at a function or an instruction. |
| `interrupt-call` | Stop a running call from another thread. `invoke … :on-start` gives you the call to stop. |

### Conditions and restarts

| Condition | When |
|-----------|------|
| `wat-syntax-error` | Bad WAT text; has line and column. |
| `wasm-binary-error` | Bad `.wasm` octets; has the offset. |
| `wasm-validation-error` | A module that does not type-check. |
| `wasm-link-error` | An import is missing or has the wrong type. |
| `wasm-trap` | A runtime error; one subclass per kind, such as `wasm-integer-divide-by-zero`. |
| `wasm-exception` | A WebAssembly exception that reached Lisp. |
| `wasm-host-error` | A Lisp error inside a host function; the original is its cause. |
| `wasm-exhaustion` | Out of fuel or out of stack. |
| `wasm-not-supported` | The engine lacks a capability. |

| Restart | What it does |
|---------|--------------|
| `use-value` | Use a value you supply: a name's index, a trapped instruction's result, a missing import. |
| `skip-field`, `skip-section` | Leave out a bad field or custom section and go on. |
| `retry-instruction` | Run the trapped instruction again, after you fixed what it needed. |
| `restart-frame` | Run a frame again from its start, with any redefinition in place. |
| `return-from-frame` | Return values of your choice from a frame. |
| `step-into`, `step-over`, `step-out` | Carry on while stepping. |
| `use-null` | Save a snapshot with null where a value cannot be written. |

## Tests

```bash
cl-repo test
```

runs `wasm-protocol/tests`: the spec suites, binary round trips, validation messages and the engine protocol's own checks.

Demos: [cl-stack-demos `harness/wasm`](https://github.com/egao1980/cl-stack-demos/tree/main/harness/wasm) walks through all of this with output, and [`harness/micro`](https://github.com/egao1980/cl-stack-demos/tree/main/harness/micro) shows the WAT mode of cl-stack-micro.

## License

MIT
