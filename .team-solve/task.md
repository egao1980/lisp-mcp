---
system: lisp-mcp
test-system: lisp-mcp/tests
brief: README.md
---

Slice (lisp-mcp#127): several server roots.

- `--root DIR` may be given more than once (`lisp-mcp:main` arguments). Each is a bound; the first is the server's default root, used when a request names no `Lisp-Mcp-Root`.
- A `Lisp-Mcp-Root` header naming an existing directory inside any root is accepted (200, and the session resolves paths there); inside none, 403.
- `lisp-mcp:make-lisp-mcp-server :root` accepts a directory or a list of directories (first = default).
- One `--root`, or none (the current directory / MCP_PROJECT_ROOT), behaves exactly as before; every existing test keeps passing.

Locked: the README section "Several roots (#127)"; tests `several-roots-bound-the-server` and `make-lisp-mcp-server-takes-a-list-of-roots` in tests/single-server-test.lisp. Version 0.23.0 in lisp-mcp.asd (both systems that carry 0.22.1).