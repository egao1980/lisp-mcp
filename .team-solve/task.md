---
system: lisp-mcp/agent
test-system: lisp-mcp/agent/tests
brief: README.md
---

Slice (lisp-mcp#153): lisp-mcp/agent uses only lisp-mcp's exports.

- Export from `lisp-mcp` the names in the README paragraph "In-process interface (#153)" (the same list as `*catalog-interface*` in tests/agent/interface-test.lisp). Each one has a docstring: a function's, a variable's, or `(setf (documentation …))` for struct accessors.
- New `lisp-mcp:close-state` (see README). `close-lisp-tools` keeps its own `%closed` and event-queue bookkeeping, then calls `close-state`.
- `src/agent/*.lisp` names no unexported lisp-mcp symbol: `lm::x` becomes `lm:x`.
- Existing tests in `lisp-mcp/tests` and `lisp-mcp/agent/tests` stay green. Both must pass.
- Versions: `lisp-mcp` 0.29.0 (now 0.28.0), `lisp-mcp/agent` 0.17.0 (now 0.16.0) and its `lisp-mcp` floor 0.29.0.

Locked: the README paragraph; tests/agent/interface-test.lisp (`lisp-mcp-exports-the-catalog-interface`, `agent-reads-no-lisp-mcp-internal`, `close-state-is-idempotent-and-drops-the-hooks`) and its component in lisp-mcp.asd.

Known:
- Every name in the list is already defined in lisp-mcp today. Only `close-state` is new.
- Short names (`arg`, `job-id`, `*verbose*`) become external. Check that every package that `:use`s lisp-mcp (tests included) does not clash. Before exporting, search egao1980 dependents for `lisp-mcp::` uses (cl-stack-code loads lisp-mcp/agent).
- Other contracts on this repo (#93, #151) also target 0.29.0. Whichever lands later takes the next version.
