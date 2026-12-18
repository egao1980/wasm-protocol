# Test fixtures

- `spec/`: the WebAssembly spec suite, core `.wast` files at tag `wg-2.0` (see `spec/SOURCE`).
- `binary/*.wat`: curated modules for the binary format; `binary/*.wasm` is the `wat` crate's encoding of each.
- `reference/<name>.txt`: the `wat` crate's encoding of every text module (and quote module outside `assert_malformed`) of `spec/<name>.wast`, one `<line> <hex>` row per module, keyed by the line of the command (`wast-command-line`); `<line> refused <why>` when the crate refuses the module.

Regenerate `binary/*.wasm` and `reference/` (wasmtime-py 51.0.0, whose `wat2wasm` is the `wat` crate that `wasm-tools parse` uses):

    uv run -q --with wasmtime==51.0.0 python -I tests/fixtures/gen_reference.py
