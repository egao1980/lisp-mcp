---
system: lisp-mcp
test-system: lisp-mcp/tests
brief: README.md
---

Slice (lisp-mcp#172): read-only roots for the source tools.

- `lisp-mcp:make-lisp-mcp-server :read-roots LIST` (default NIL). `lisp-mcp:main` takes `--read-root DIR`, repeatable, as a `:list` option (plist key `:read-root`), and `--help` lists it. No environment fallback.
- `source-outline`, `source-read`, `source-check`: an absolute path inside a read root is accepted.
- `edit`: such a path is a tool error whose text contains "read-only", and nothing is written.
- `source-find-*` and `source-packages` do not scan read roots.
- Without read roots nothing changes. `outside-every-root-is-refused` stays green ("outside").
- Existing tests stay green.

Locked: the README bullet "Read-only roots (#172)"; tests/read-roots-test.lisp (`read-root-sources-are-readable`, `read-root-refuses-edits`, `read-roots-are-not-scanned`, `outside-every-root-is-refused`, `read-root-command-line`) and its component in lisp-mcp.asd. Version 0.29.0 in lisp-mcp.asd (the `lisp-mcp` system, now 0.28.0). If another contract lands first, take the next version.

Known: the tests pass true names (`truename`). Today a path through a symlink to a file inside the root (macOS `/var/...` against a `/private/var/...` root) is refused as outside. That is a separate bug, lisp-mcp#175, not part of this slice.
