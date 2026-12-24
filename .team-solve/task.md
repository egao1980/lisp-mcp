---
system: lisp-mcp
test-system: lisp-mcp/tests
brief: README.md
---

Slice (lisp-mcp#148): the `ui` tool group over ui-protocol 0.3.0's agent access.

- Tools `ui-list`, `ui-tree`, `ui-find`, `ui-act`, `ui-wait`, `ui-capture` and the resource template `lisp-ui://{run}/tree`, as the README section "UI tools (0.25.0, #148)" describes them: arguments, result text, tool errors, approval through an MCP input request, the caller name, listing rules, the subscription.
- A new tool group `ui` (prefix `ui-`), an image group, in the presets `image` and `all`, in catalog order after `inspect`. Server instructions get a short `UI` part.
- The tools evaluate code in the connected image (`repl:repl-eval`) that calls ui-protocol's **exported** symbols only (`stack-ui:ui-runs`, `ui-tree`, `ui-tree-text`, `ui-find`, `ui-act`, `ui-wait-for`, `ui-watch`, `ui-unwatch`, `ui-capture`, `find-ui-run`, `ui-run-ui-thread`, `ui-run-backend`, `backend-capabilities`, `*ui-agent*`, the conditions, their readers and the restarts `approve` / `deny`; `stack-policy:policy-explain`). No `pkg::internal`, no reading of slots. lisp-mcp gets no ASDF dependency on ui-protocol, policy-protocol or log-protocol: nothing of them is loaded into the server.
- Which ui tools are listed is a rules question: extend the Datalog program in `src/visibility.lisp` with facts (the image has ui-protocol, a live run can capture) and rules. No `cond` chain beside it.
- The client's name comes from `mcp:mcp-initialize` (an exported generic function; specialize it on `lisp-mcp-server`), kept per session. Whether a session can be asked is `mcp:mcp-session-protocol-version` against `mcp:+mcp-legacy-protocol-version+`. Ask with `mcp:request-elicitation` (`:id "approve"`, params a JSON object). mcp-protocol's exports only.
- Text values that go into the image are written with `repl:wire-form-string`; nothing a client sends is interned or evaluated there (role, class and action names are looked up, not read).
- Existing tests stay green. Version 0.25.0 in lisp-mcp.asd (every system there that carries 0.24.1). README: the "Tool groups", "Tools" and "Which tools are listed" sections and the catalog numbers follow the change.

Locked: the README section "UI tools (0.25.0, #148)" and the `lisp-ui://{run}/tree` row; `tests/ui-tools-test.lisp`; the changed expectations in `tests/groups-test.lisp` (the `ui` group, 57 tools, the budgets) and `tests/visibility-test.lisp` (57 tools); `"ui-protocol"` under `:cl-repo :ci :with` and the `ui-tools-test` component in lisp-mcp.asd.

Known about the image side (ui-protocol 0.3.0, found while the contract was written):

- A headless run's UI thread is the thread that called `make-headless-ui`. From another thread `ui-tree`, `ui-find`, `ui-act` wait for that thread to step the run; when it has ended they wait forever. Check `(bt:thread-alive-p (stack-ui:ui-run-ui-thread run))` first.
- `ui-wait-for` from another thread is real time; `ui-watch`'s function runs off the UI thread.
- A key path may hold integers: `("main" "items" 2 "remove")`.
- `backend-capabilities` is a plist (`:capture t`).
- A tool handler may run in a worker thread (jobs, the bounded handler): `mcp:*mcp-input-responses*` and a `signal` of `mcp:mcp-input-required` belong to the request's thread.
- Other lanes work in this repo: add new source files for the tools, and touch existing files only where the registry, the groups, the visibility rules, the resources and the server need it. Do not edit `tests/` (other than nothing: it is sealed) and do not touch the Miser host tests.

Windows: PowerShell, not Git Bash. `cl-repo` is `C:\Users\egao1\.roswell\bin\cl-repo.cmd`. Lisp source is read and edited only through the `lisp-code` MCP tools; one named `lisp-image` connection for the live loop.
