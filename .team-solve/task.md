---
system: wasm-protocol
test-system: wasm-protocol/tests
brief: COMPACT-CODE.md
---

# Direct compact code, issue 60

Implement COMPACT-CODE.md for 0.19.0 in src/ and wasm-protocol.asd. Existing tests are registered. This protocol work is claimed by direct-6ab9. The coordinator owns backend integration, demo, release, queue and CI. Only edit this checkout. Follow the parent workspace AGENTS.md and .lisp-workspace/AGENTS.md. Use scripts/run_cmd.sh, only lisp-mcp source and edit tools for Lisp and ASD, and lisp-image with a uniquely named live session for testing. Avoid generated changes under tests/. Use public APIs across systems.
