---
system: lisp-mcp
test-system: lisp-mcp/tests
brief: README.md
---

Slice (lisp-mcp#93): the code index (#91) kept on disk, so a restart does not read every file again.

- `lisp-mcp:make-lisp-mcp-server :index-cache DIR` (default NIL, off). `lisp-mcp:main` takes `--index-cache DIR`, env fallback `LISP_MCP_INDEX_CACHE`; `--help` lists it.
- One file per root in DIR, written before the tool that changed the index returns; loaded when the server's index is first made.
- Header (first form): `(:lisp-mcp-index :version V :lisp L :root R ...)`; V = `(asdf:component-version (asdf:find-system "lisp-mcp"))`. A mismatched or unreadable file is ignored (no error) and written again.
- Entries trusted only when date and size match (same `stable-date-p` rules). Read with `*read-eval*` nil.
- Without `:index-cache` nothing changes; every existing test keeps passing.

Locked: the README paragraph "Index on disk (#93)"; tests in tests/index-cache-test.lisp (`index-cache-warm-start`, `index-cache-reads-changed-files-again`, `index-cache-off-by-default`, `index-cache-ignores-a-stale-or-broken-file`, `index-cache-command-line`). Version 0.29.0 in lisp-mcp.asd (the `lisp-mcp` system, now 0.28.0).
