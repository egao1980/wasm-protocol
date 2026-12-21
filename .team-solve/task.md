---
system: wasm-protocol
test-system: wasm-protocol/tests
brief: COMPACT-CODE.md
---

# Shared compact code, issue 62

Implement the new section of COMPACT-CODE.md for 0.20.0 in src/ and wasm-protocol.asd. The existing tests are registered. This work is claimed by shared-code-87e2. The coordinator owns backend integration, release, queue and CI. Only edit this checkout. Follow the parent workspace AGENTS.md and .lisp-workspace/AGENTS.md. Use scripts/run_cmd.sh from the workspace, only lisp-mcp source and edit tools for Lisp and ASD, and lisp-image with a uniquely named live session for testing. Use only public APIs across systems. Do not spawn agents.
