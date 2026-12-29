# lisp-mcp

A Common Lisp [MCP](https://modelcontextprotocol.io) server with three layers. Built on [`mcp-protocol`](https://github.com/egao1980/mcp-protocol).

| Layer | Library | What it gives an agent |
|-------|---------|------------------------|
| **Source** (read only) | [`lisp-source-protocol`](https://github.com/egao1980/lisp-source-protocol) | Outline, form text and file hash, read-check and lint, paren imbalances with a suggested fix, static definitions, references and packages. Never evaluates (`#.` refused) and never interns. Every `#+`/`#-` branch is a form whatever the server's own features: the outline shows its prefix (`#-sbcl defun impl`). |
| **Edit** (structural) | same | One `edit` tool takes a list of ops: replace, insert, delete; wrap, splice, raise, slurp and barf, transpose, move (also across files), repair; rename-symbol, add-export, new-file. They run in order on the text the earlier ones left, and the call writes all of them or none. Inserted code is re-indented in place; every `#+`/`#-` form and every comment in it is written. Each step is re-read and refused if it would unbalance the file; a stale `expected_hash` refuses the call. |
| **Live image** | [`repl-protocol`](https://github.com/egao1980/repl-protocol) + [Swank](https://github.com/egao1980/repl-backend-swank) / [Slynk](https://github.com/egao1980/repl-backend-slynk) | Eval, compile (notes mapped to file positions), load-system, run-tests, debugger (a value, not a hang) with stepping, inspector, xref, threads, Slynk channels. The image is a separate process, so this server never runs project code. |

## Run

```bash
ros install egao1980/lisp-mcp            # or put the checkout on the ASDF path
lisp-mcp --root ~/src/my-project         # stdio
lisp-mcp --transport http --token-file F # one server for every session (POST :7391/mcp; see below)
lisp-mcp --spawn slynk                   # start with a fresh SBCL+Slynk image attached
lisp-mcp --attach 127.0.0.1:4005         # or attach to your running Sly (--backend swank for SLIME)
lisp-mcp --spawn python                  # or start with a Python session (node, shell, powershell)
lisp-mcp --tools code                    # only some tool groups (see Tool groups)
```

You can set the root with `--root` or `MCP_PROJECT_ROOT`. Every path is resolved inside it.

**Command line (0.26.0, [#157](https://github.com/egao1980/lisp-mcp/issues/157)).** `lisp-mcp --help` lists every option and the environment variable each falls back to. Options are declared with cli-protocol: an unknown option (`--tool-lst`), a bad value (`--port abc`, `--transport ftp`) or a stray argument prints the error and exits 2; before, the first two were ignored or raised a raw `parse-error`. `--key=value` works too. `LISP_MCP_VERBOSE` (`0` / `false` is off) and `LISP_MCP_TOKEN` (no secret on the command line) are read as before, outside the option table.

**A root with many repositories (0.17.0, [#82](https://github.com/egao1980/lisp-mcp/issues/82)).** `edit`, pattern locators, `source-outline` and `source-check` read the files of the file's own repository: the nearest directory up to the root that holds `.git` (a directory, or the file a git worktree has). With no `.git` below the root, see **A file in no repository** below. `rename-symbol` renames in the repository of its path. `source-find-definitions`, `source-find-references` and `source-packages` read the whole root (from the code index since 0.18.0). Parsed files are cached up to `*source-cache-limit*` source bytes (4 MB, about 100 MB of heap), least recently used first out; files that left the disk leave the cache. Before 0.17.0 every edit read every file under the root (7000 files, 10 s and 1.7 GB in a workspace), and the cache kept them all, deleted worktrees included, until the heap ran out.

**Code index (0.18.0, [#91](https://github.com/egao1980/lisp-mcp/issues/91)).** The server keeps a small summary of every project file: the symbol names it mentions, its package forms and its macro heads. A file is read again only when its write date or size changes, a directory listed again only when its write date does. An `edit` after a one-file change reads that file; indentation is learned again only when a macro or package form changed, from the macro files alone. `source-find-definitions` and `source-find-references` parse only the files that name the symbol, and `source-packages` answers from the kept package forms. A whole-root scan does not push the files edits work on out of the parsed-source cache. The summaries are capped at `*code-index-limit*` (160 MB estimated; a 7600-file workspace takes about 30 MB), least recently used first out. Since 0.38.1 it keeps the names and places of the package forms, not their parsed trees. On that workspace: a warm `edit` 2–10 ms (was 10–175 ms), `source-find-definitions` 0.06 s warm and 7 s cold (was 17–20 s every call), `source-find-references` and `source-packages` 0.05 s warm (was 17 s).

**Index on disk (0.29.0, [#93](https://github.com/egao1980/lisp-mcp/issues/93); SQLite since 0.37.0, [#217](https://github.com/egao1980/lisp-mcp/issues/217)).** Off by default. `--index-cache DIR` (else `LISP_MCP_INDEX_CACHE`; `make-lisp-mcp-server :index-cache DIR`) keeps the code index of each root in one SQLite database in DIR, so a restart does not read every file again.
- One row per file. A call that changed the index writes the changed rows before it returns; before 0.37.0 it wrote the whole index. The index thread writes every 500 files, so a build that was cut short goes on from there.
- A row is used only when it was made by the same lisp-mcp version, Lisp version (symbol hashes are SXHASH) and root, and when the file's write date and size match, under the same rules as in memory (`*racy-window*`).
- A summary dropped from memory past `*code-index-limit*` comes back from its row; its file is not read again.
- A damaged database is logged, removed and built again. No tool call fails for it.
- The database is open only while it is used, and several servers may share one. SQLite comes with [cl-stack-sqlite](https://github.com/egao1980/cl-stack-sqlite) on every platform.
- Files `index-*.sexp` in DIR are from older versions and can be deleted.
- On a workspace of 8,900 files (SBCL): first build 8.7 s, restart 0.9 s (was 1.3 s), saving one changed file 2 ms (was 360 ms), 14 MB on disk (was 23 MB).

**Calls at once (0.19.0, [#90](https://github.com/egao1980/lisp-mcp/issues/90)).** Over stdio each request runs on a thread of its own (mcp-backend-stdio 0.4.0), so a slow `repl-eval`, `repl-spawn` or `repl-run-tests` no longer holds `source-read` or another call: a `source-read` during a 5 s `repl-eval` answers in 0.06 s (was 4 s). `edit` calls run one at a time: two edits of one file both land, the second on what the first wrote; `compile=true` compiles after. Connection and channel names are picked under the state lock. Request and job threads print and read with the server's settings, not the standard ones a new thread starts with. An edit item with a key it does not take (`dry_run` inside an item, a typo) is refused with its index before anything is written ([#98](https://github.com/egao1980/lisp-mcp/issues/98)).

**Feature expressions (0.19.1, [#100](https://github.com/egao1980/lisp-mcp/issues/100)).** `edit` `replace` on the feature expression of a `#+` / `#-` form (`path:1.0`, or a `line:col` on it) writes it (lisp-source-protocol 0.4.6). Before, it failed with `invalid number of arguments: 1`. `insert` and `delete` there are refused: edit the guarded form or the whole `#+` form. Request threads take the printer and reader settings from rpc-backend-stdio 0.6.2; the server no longer passes them itself ([#102](https://github.com/egao1980/lisp-mcp/issues/102)).

**Serial runtimes (0.19.3, [#104](https://github.com/egao1980/lisp-mcp/issues/104)).** Needs repl-protocol 0.11.2: calls on one connection take a per-connection turn. Swank, Slynk, Python (0.4.0), shell (0.4.0) and PowerShell (0.3.0) run calls side by side; Node.js and browser pages (CDP 0.2.2) take them one at a time, and the debug tools take turns everywhere. A debugger stop on a CDP connection is the pending call's result, so the debug tools never wait for it. Older backends are refused with the version they need. Tests use repl-protocol exports only ([#101](https://github.com/egao1980/lisp-mcp/issues/101)).

**Inspector handles (0.20.0, [#109](https://github.com/egao1980/lisp-mcp/issues/109)).** An image has one inspector per connection, so an inspect sequence spread over several requests could interleave with another client's. `inspect`, `inspect-condition`, `inspect-frame-var` and `inspect-history` now name a handle on the title line (`[inspector i3]`); `inspect-part`, `inspect-action` and `inspect-back` take it as `inspector`. A call with a handle runs under the connection's turn; when another call moved the inspector since, the view is built again first (its root, then the parts it took), so the call acts on the view that handle last showed. On a Lisp image `inspect` with code evaluates once and keeps the value, so a rebuild never runs the code again; other runtimes run it again. After `inspect-action` a handle cannot be rebuilt: once another call moves the inspector, it answers `Inspector i3 … call inspect again`. Calls without `inspector` act on the current view, as before. Handles are per server. Slynk keeps an inspector per connection; Swank keeps one for the whole image, so since 0.26.0 ([#111](https://github.com/egao1980/lisp-mcp/issues/111)) a call with a handle on a Swank connection always builds its view again first, as another connection (of this server or another) may have moved it. After an `inspect-action` that handle acts on the current view. Needs repl-protocol 0.12.2, whose `repl-eval-in-frame` gives the bare value on Swank too ([repl-protocol#68](https://github.com/egao1980/repl-protocol/issues/68)).

**Slynk by default (0.21.0, [#112](https://github.com/egao1980/lisp-mcp/issues/112)).** `repl-spawn` and `repl-connect` (and `--attach`) use `backend` slynk when a call names none. Swank loads only when a call says `backend swank`. A Swank image has `:swank` on `*features*` while it compiles libraries, and a `#+swank` form (clack's handler) went into fasls a plain build shares. Connections of a default spawn are named `slynk-N`. To keep Swank, pass `backend swank` (`--attach … --backend swank` for SLIME).

**Project scans are bounded (0.24.1, [#137](https://github.com/egao1980/lisp-mcp/issues/137)).** `source-check`, locators and edits read the other files of a file's repository; a file in no repository falls back to the whole root, which on a home-directory root was 16k files and exhausted the heap. One scan now reads at most `*project-read-limit*` (48 MB of source, about 1.2 GB parsed) and only while the heap is under 60% full; the files past that are listed in the `skipped` note and the file itself is still checked.

**A file in no repository (0.26.0, [#138](https://github.com/egao1980/lisp-mcp/issues/138)).** With no `.git` between the file and the root (nor in the root), the scope is the nearest directory with an `.asd`; with none, the root when it holds at most `*no-repository-file-limit*` (2000) Lisp files, else the file's own directory. Counting stops at the limit. Before, a file in a plain directory under a home-directory root indexed every Lisp file under home (about 10 minutes on the first call).

**Other readtables' syntax (0.24.0, [#135](https://github.com/egao1980/lisp-mcp/issues/135)).** Files that use reader macros the standard readtable lacks are indexed and edited (lisp-source-protocol 0.5.0): `#w(…)`, `#?"…"`, `#@x`, and `[…]` / `{…}` after `(in-readtable x)` or an `eval-when` that sets `*readtable*`. The server never loads a readtable: each such region is one opaque form found by a simple rule (`#` + unknown sub-character, then a `(…)` / `[…]` / `{…}` group closed as Lisp would, or a `"…"` string, or else the rest of the token). `source-check` lists each as `note opaque-syntax: … read opaquely`; outline, locators (`_` takes a region), find-* and every `edit` op work around and on the forms holding them, and a region's text changes only when an edit replaces, moves or deletes that form. Where the rule guesses wrong (a closer inside the region's own comment or string syntax, e.g. WAT `(; ) ;)`), the file reads with a reader error and an edit that would add one is refused; nothing broken is written. `repl-compile` with a `locator` and `edit` with `compile: true` compile such a form with the readtable its file selects (0.35.0, [#201](https://github.com/egao1980/lisp-mcp/issues/201)): the selecting form is evaluated in the image, for that call only, so the readtable must exist there (load the system first); otherwise the image's error is shown. A macro character set by a separate top-level form is not seen. The agent permission scanner counts a region as `lisp:read-eval` (its reader macro runs when the image reads it).

**Stack or heap exhausted (0.17.0, #82).** A tool that exhausts the stack (deeply nested input) or the heap returns a tool error (`edit stopped: Control stack exhausted …`). Before, the `STORAGE-CONDITION`, which is no `ERROR`, ended the server.

**Heap guard (0.26.0, [#139](https://github.com/egao1980/lisp-mcp/issues/139)).** SBCL cannot recover when the heap runs out inside a GC, so a call that kept consing still ended the server and every session's images. After each GC that leaves the heap above `*heap-limit-fraction*` (0.5; 0.75 before 0.34.0) of the dynamic space, every running tool call is stopped with a tool error (`… stopped: the heap held N MB after a GC, over the M MB limit …`); unwinding frees what it held, and the next call runs. The log says when it fired. The limit is half the heap because the collector copies what is live: in a test at 0.75, eight concurrent searches ran out inside the next GC.

**Searches of a large root (0.34.0, [#192](https://github.com/egao1980/lisp-mcp/issues/192)).** `source-find-references`, `source-find-definitions` and `source-packages` read one parsed file at a time; before, a search held every file that named the symbol, and a few at once exhausted the heap. A search stops after `*search-seconds*` (60; 40 since 0.36.0), or when the heap has little room, and returns what it found, then a line `PARTIAL:` with the reason and the number of files not searched. Search a narrower root, or call again: files already indexed are not read again.

**One-file calls do not wait for the index (0.36.0, [#213](https://github.com/egao1980/lisp-mcp/issues/213)).** One thread per directory builds the code index; calls share it. Before, every call scanned the tree itself, and `source-outline`, pattern locators and `edit` hung until the scan was done.
- `source-outline`, locators and `edit` wait at most `*project-seconds*` (0.4) for the `&body` macros of the other files. An `edit` without them says so in a `Note:` line; its code may be indented like a function call.
- They read the file's own repository without the repositories and worktrees below it.
- `source-find-*` and `source-packages` wait for the index up to three quarters of `*search-seconds*` (40, was 60), then answer from the files known so far. The `PARTIAL:` line says how far the index is.
- `rename-symbol` over many files needs all of them: until the index has them, it is refused and nothing is written.
- The index on disk (`--index-cache`) is read by the index thread too.
- Scans leave out `node_modules`, `~/Library` on macOS, and each `--skip NAME-OR-PATH`. Their files can still be read and edited.
- `*code-index-limit*` is 160 MB (was 64): a home directory with 18,000 Lisp files did not fit, so every search read files again. `*source-cache-limit*` is 4 MB of source (was 16), about 100 MB of heap.

Claude Code:

```bash
claude mcp add lisp-mcp -- bash -c 'cd /path/to/lisp-mcp && exec cl-repo run -- ros +Q -- roswell/lisp-mcp.ros --root "$0"' "$PWD"
```

`cl-repo run` installs the dependencies from GHCR first and puts them on the
ASDF registry. `+Q` keeps Quicklisp out: Roswell's `-Q` turns it on.

`.mcp.json`:

```json
{ "mcpServers": { "lisp-mcp": { "command": "lisp-mcp", "args": ["--root", "."] } } }
```

## One server for every session (0.22.0, [#118](https://github.com/egao1980/lisp-mcp/issues/118))

One long-lived process over `--transport http` on loopback serves both tool sets to every client session. Clients connect by URL; images live in the server, so a dropped client or a reconnect keeps them. Since 0.27.0 ([#85](https://github.com/egao1980/lisp-mcp/issues/85)) it serves on the stack's own HTTP/1.1 server, `http-server-backend-async` (io-socket, event-backend-libuv), not hunchentoot; a caller of `serve-http` that set `http-server-protocol:*http-server-backend*` keeps its backend.

```sh
lisp-mcp --transport http --port 7391 --root ~/Projects --token-file ~/.local/state/lisp-mcp/token \
         --log ~/.local/state/lisp-mcp/server.log [--orphan-timeout SECONDS] [--save-idle SECONDS [--image-dir DIR]] [--no-token]
# endpoints: POST http://127.0.0.1:7391/mcp (all), /code, /image   health: GET /health → "lisp-mcp 0.22.0"
```

- **Endpoints.** `/mcp` has every tool (or the `--tools` groups). Without `--tools` the process also serves `/code` and `/image`, servers of the `code` and `image` presets: a client that used two stdio servers mounts the two URLs under the same names, so its tool names do not change. Each endpoint has its own sessions and images. Each HTTP request runs on a server thread of its own: an eval that blocks holds only its request; a `source-read` from another session answers meanwhile.
- **Sessions own images.** The owner is the MCP session (`Mcp-Session-Id`). Each session has its own connections, default connection, channels and tool visibility, so two sessions can each spawn `img` and never see or disturb the other's. Clients that send no session id share one default space (as stdio does).
- **Other sessions' images.** `repl-list` shows them after the session's own: name, session label (`s3`; never the session id, which is that session's credential), `live` or `ended`, idle time. They are not addressed by name. `repl-connect {"adopt": "NAME"}` takes one over (`name` renames it; `LABEL/NAME`, e.g. `s3/img`, picks the session when two have that name); then it is the caller's, to use or `repl-disconnect`.
- **When a session ends** (DELETE, or idle past the transport's session timeout, 3600 s) its images are kept and listed as `ended`: a reconnecting client adopts them. `--orphan-timeout SECONDS` stops the images of an ended session nobody adopted within that time. Default: keep. The server looks once a minute by itself; before 0.37.1 it looked only during a request, so images stayed when every client had left ([#219](https://github.com/egao1980/lisp-mcp/issues/219)). An image with a running job is left to finish it, for a day at most.
- **Idle images go to disk (0.38.0, [#220](https://github.com/egao1980/lisp-mcp/issues/220)).** With `--save-idle SECONDS` an SBCL or CCL image that no call has used for that long is written to a file (`--image-dir DIR`, mode 0700; default: a directory in the temporary one) and its process ends. The connection keeps its name; `repl-list` says `on disk (106 MB), idle 2 h`. The next call on it starts it again (0.45 s for an image with lisp-mcp and its HTTP server loaded) and its answer says so.
  - Kept: definitions, variables, packages, foreign libraries. Gone: threads, open files, sockets, channels, inspectors.
  - Stays in memory: an image with a running job, in the debugger, with threads of its own (a web server), attached with `repl-connect`, on another Lisp or on Windows. The log says why.
  - A restarted server lists the images it finds in the directory; `repl-connect {"adopt": "NAME"}` takes one.
  - `repl-disconnect` deletes the file. The file of an ended session is deleted after 7 days, or earlier, oldest first, when the directory holds more than 10 GB. `--orphan-timeout` does not touch images on disk.
- **Root per session.** `--root` bounds the server. A request may narrow it with the header `Lisp-Mcp-Root: <absolute dir>` (an existing directory inside `--root`, else 403). Relative paths, containment checks, edits and spawn directories then use that root.
- **Several roots ([#127](https://github.com/egao1980/lisp-mcp/issues/127)).** `--root` may be given more than once: each is a bound, and the first is the default root (what tools resolve against when a request names no `Lisp-Mcp-Root`). A `Lisp-Mcp-Root` inside any of them is accepted; outside all of them, 403. `make-lisp-mcp-server :root` takes a directory or a list of directories (the first is the default). One `--root`, or none (the current directory), behaves as before. For Windows, where projects live on other drives than the home directory.
- **Read-only roots (0.30.0, [#172](https://github.com/egao1980/lisp-mcp/issues/172)).** `--read-root DIR` may be repeated (`make-lisp-mcp-server :read-roots (list dir …)`). There are none by default.
  - `source-outline`, `source-read` and `source-check` accept an absolute path inside a read root. The result names the file by that path.
  - `edit` refuses such a path: a tool error that says the root is read-only, and nothing is written.
  - `source-find-definitions`, `source-find-references` and `source-packages` do not scan read roots.
  - A relative path still resolves against the session's root. A path outside every root and read root is refused as before.
  - Use it for installed system sources, such as `~/.local/share/cl-repository/systems/`.
- **Guard.** Binds 127.0.0.1 by default. Host and Origin must name the loopback server (`middleware-cors:wrap-origin-guard`, through `mcp-backend-streamable-http:make-mcp-app`), else 403. Bodies over 8 MiB are refused (`http-server-protocol:*max-request-body-bytes*`).
- **Token.** HTTP mode needs `Authorization: Bearer <token>`; the token is read from `--token-file` (keep it 0600) or `LISP_MCP_TOKEN`. The server evaluates code, and a loopback port is open to every local process. Missing or wrong → 401 with `WWW-Authenticate: Bearer` (compared in constant time). Order (0.34.1, [#195](https://github.com/egao1980/lisp-mcp/issues/195)): the Host / Origin guard, then the token, then the path and `Lisp-Mcp-Root`. A foreign Host or Origin gets the same 403 with or without a token and whatever root it names; an unknown path is 404 and a bad `Lisp-Mcp-Root` 403 only for a caller with the token. There is no OAuth: `/.well-known/…` and `/register` answer 404 with a line that says so, also without a token (0.34.0, [#190](https://github.com/egao1980/lisp-mcp/issues/190)). A client that shows `Dynamic Client Registration rejected` got a 401 earlier and kept that state; a reconnect did not clear it. Check `server status` and `server headers`, then restart the client session. Since 0.33.0 ([#177](https://github.com/egao1980/lisp-mcp/issues/177)) the check is mcp-backend-streamable-http's `:authenticate` (`bearer-authenticator`): tool handlers see the caller as `rpc-protocol:*rpc-principal*` (`:owner`), and a session serves only the caller that opened it. `--no-token` turns it off for a throwaway run. `GET /health` needs no token and tells only the version.
- **Quiet (#117).** A client that did not send `logging/setLevel` gets responses, `tools/list_changed` and the `resources/updated` it subscribed to; nothing else. A job's end: `job-wait`, `job-status`, or subscribe to `lisp-job://jN`. The server's own notes go to `--log FILE`, never to stdout or stderr.
- **Why it ended (0.34.0, [#192](https://github.com/egao1980/lisp-mcp/issues/192)).** The log gets a line with the time when the server ends, when a condition nobody handles ends it, and when the port is taken (one line, exit status 3). A heap exhausted inside a GC ends the process before any Lisp code can run: SBCL writes that to stderr, which the launcher keeps.
- **Launcher.** The workspace launcher (`lisp-mcp.sh server start|status|stop|restart|headers|url`) starts one server per user under a lock, keeps its pid, port, version and token in `${XDG_STATE_HOME:-~/.local/state}/lisp-mcp/`, and prints the headers a client sends (Claude Code `headersHelper`).
- Over HTTP a notification outside a request (`resources/updated`, `list_changed`) is not delivered: the transport has no GET stream.

## Tool groups

`--tools GROUPS` (or `LISP_MCP_TOOLS`) picks what a server offers: a comma list of `source`, `edit`, `output`, `repl`, `debug`, `inspect`, `ui`, `jobs`, or the presets `code` (= `source,edit,output`), `image` (= `repl,debug,inspect,ui,jobs,output`) and `all` (the default). The server instructions cover only the groups that are on. The image resources (`repl://…`) and the image log messages come with the image groups, `lisp-ui://` with `ui` (0.25.0), `lisp-source://` with `source`, `lisp-output://` with `output`. Without an image group, the image arguments of the source and edit tools (`live`, `compile`, `connection`) are left out of their schemas.

One binary then runs as two servers. An agent that loads only the static tools does not pay for the image ones:

```json
{ "mcpServers": {
    "lisp-code":  { "command": "lisp-mcp", "args": ["--root", ".", "--tools", "code"] },
    "lisp-image": { "command": "lisp-mcp", "args": ["--root", ".", "--tools", "image"] } } }
```

The two are separate processes: compile an edit with `repl-compile` on `lisp-image` (`compile: true` on an edit needs both groups in one server).

**Catalog size.** `tools/list` is about 19.4 KB for all 57 tools (0.25.0: the six `ui` tools add 2.5 KB; 0.24: 16.5 KB for 51) (`--tool-list all`, or with a Lisp image connected that has ui-protocol loaded; with no connection only the tools that need none are listed, see [Which tools are listed](#which-tools-are-listed-0140)) (0.4.1: 35 KB for 63; 0.9.1: 18.7 KB for 57). The `code` preset (`--tools code`) is 3.3 KB (0.11.0: 3318 bytes) (0.9.1: 5.3 KB). Common arguments (`path`, `locator`, `expected_hash`, `dry_run`, `compile`, `connection`, `symbol`, `package`, `context`, `verbose`, ...) carry no description in the schemas. The server instructions explain them, and the locator syntax, once. The test suite keeps a budget for the whole catalog and for each group.

Step-by-step sessions (edit → compile → debug → inspect): [cl-stack cookbook](https://github.com/egao1980/cl-stack/blob/main/docs/cookbooks/lisp-mcp.md).

## Tools

- **source:** `source-outline`, `source-read`, `source-check`, `source-find-definitions`, `source-find-references`, `source-packages`
- **edit:** `edit`
- **repl:** `repl-spawn`, `repl-connect`, `repl-list`, `repl-disconnect`, `repl-eval`, `repl-compile`, `repl-load-system`, `repl-run-tests`, `repl-interrupt`, `repl-output`, `repl-describe`, `repl-documentation`, `repl-arglist`, `repl-apropos`, `repl-complete`, `repl-macroexpand`, `repl-xref`, `repl-find-definitions`, `repl-threads`, `repl-trace`, `repl-channel-open`, `repl-channel-list`, `repl-channel-close`
- **debugger:** `debug-state`, `debug-backtrace`, `debug-frame-locals`, `debug-frame-source`, `debug-eval-in-frame`, `debug-step`, `debug-invoke-restart`, `debug-return-from-frame`, `debug-restart-frame`
- **inspector:** `inspect`, `inspect-part`, `inspect-action`, `inspect-back`, `inspect-condition`, `inspect-frame-var`, `inspect-history`
- **ui** (0.25.0): `ui-list`, `ui-tree`, `ui-find`, `ui-act`, `ui-wait`, `ui-capture`: see [UI tools](#ui-tools-0250-148)
- **output:** `output-read`
- **jobs:** `job-list`, `job-status`, `job-wait`, `job-cancel`

**Spawned images.** `repl-spawn` (and `--spawn`) starts `ros +Q run --` (no Quicklisp) in the root. When the root is a cl-repo project (an `.asd` at its top) and `cl-repo` is on `PATH`, the image runs under `cl-repo run --`: cl-repo syncs the project, and the image's ASDF registry has the project and the systems cl-repo installed for it, with cl-repo's fasl root, so `repl-load-system` and `repl-run-tests` of the project work. That spawn may take up to 600 s (the sync). An explicit `command` is used as given. `directory` (0.15.0, #71) starts the session in a directory under the root instead: the image's working directory, and the cl-repo project when it has an `.asd` at its top, so a repo inside a workspace gets a live image without the workspace root's sync. It is relative to the root (or absolute inside it), must exist, and may not leave the root (`..`, a symlink out). Without cl-repo the registry has only the server (swank / slynk) and the child's own configuration (`CL_SOURCE_REGISTRY`). The image starts with SIGTTIN and SIGTTOU ignored (0.7.5, repl-protocol 0.2.10, #37): it runs in a background process group on the server's terminal, where a tty read or a terminal-mode change used to stop it and its launcher (state T) until they were killed. A stopped image (ps state T, from SIGSTOP or anything else) is reported, not waited on: `repl-list` shows it as `STOPPED`, and `job-status` / `job-wait` of its jobs say so at once.

**Miser and attached images (0.27.0).** On Miser, Slynk and Swank need Miser 0.4.0 or later: an older one (0.1.0) ends `repl-spawn` with "needs Miser 0.4.0 or later" and the `MISER-EXT` symbols it lacks (repl-backend-slynk / -swank 0.3.2, [#167](https://github.com/egao1980/lisp-mcp/issues/167)). `repl-disconnect kill=true` stops only an image this server spawned; for one reached with `repl-connect` the result says nothing was killed and gives its pid ([#168](https://github.com/egao1980/lisp-mcp/issues/168)).

**`edit`.** Arguments: `edits` (required, one or more items), `path` (the items' default), `dry_run`, `compile`, `connection`. Each item has an `op` and that op's fields, plus an optional `path` and `expected_hash`:

| op | fields |
|----|--------|
| `replace` | `locator`, `code` |
| `insert` | `locator`, `code`, `where` (`after` by default, `before`, or `first` / `last` inside the target) |
| `delete` | `locator` |
| `wrap` | `locator`, `head` (e.g. `"when (ready-p)"`; empty gives `(FORM)`) |
| `splice`, `raise`, `transpose` | `locator` |
| `slurp`, `barf` | `locator`, `direction` (`forward` by default, or `backward`) |
| `move` | `locator`, `target_locator`, optional `target_path`, `where` (also `first` / `last`), `target_expected_hash` |
| `repair` | `index` of the imbalance from `source-check` (default 0; no locator) |
| `rename-symbol` | `symbol`, `new_name`; the item's own `path` limits it to that file, else every file where it resolves |
| `add-export` | `package`, `symbol` |
| `new-file` | `path`, `code` (must read cleanly; never overwrites) |

```json
{"path": "src/app.lisp",
 "edits": [{"op": "replace", "locator": "(defun start ___)", "code": "(defun start () (run))"},
           {"op": "insert", "locator": "(defun start ___)", "code": "(defun run () :ok)"},
           {"op": "delete", "path": "src/old.lisp", "locator": "(defun run ___)"}]}
```

- Items run in order. Each one sees the text the items before it left (re-parsed), so a locator can name a form an earlier item inserted.
- All or nothing: every final text is verified before the first write. A failing item writes nothing; its error starts with `edits[i]` (0-based) and carries the usual retry information (close matches, or the current form and its hash).
- `expected_hash` is checked once per file, against the file before the call.
- The result has one line per item and one line per file with its new hash. `dry_run` shows one combined diff per file. `compile: true` compiles the changed top-level forms after the writes.
- Each file is written atomically. Across files the call is not transactional: every file is checked against the disk first, but a disk failure between two writes leaves the files written so far.

**Locators are patterns (0.11.0).** A locator is an S-expression with holes (lisp-source-protocol 0.4.0), read without evaluation: `(defun foo ___)`, `(setf x _)`, `(defun foo _ ___ (:target (let ___)))`. `_` is one form, `__` one or more, `___` zero or more; symbols match by name in any package. Marks and depth: `(:target P)` is the node to return (default: the whole match), `(:deep P)` matches P at any depth below. Roles: `(:args)`, `(:doc)`, `(:decls)`, `(:body)` stand for those forms of a definition or `&body` macro (project macros too), so `(defun foo (:args) (:target (:body)))` with `where: last` appends to the body. `(:quote F)` matches F literally. A list headed by any other keyword is plain data (0.15.2, lisp-source-protocol 0.4.4): `(:version "lisp-source-protocol" _)` matches as written; a head spelled like an operator needs `(:quote …)`, e.g. `((:quote :body) ___)`. Context and pick: `(:in C P)` searches P only inside the one node C finds (C is a pattern or any locator string), `(:near LINE P)` takes the match nearest LINE (a stale line still works), `(:nth N P)` the Nth (negative from the end). They nest inside out: `(:near 120 (:in "defun foo" (setf x _)))`, `(:in (defun foo ___) (:nth 2 (let ___)))`. An inner `(:in …)` context is found inside the outer one (0.15.3, lisp-source-protocol 0.4.5). A miss says how far the closest form matched (`Matched (defun foo ___ but no (setq ___) inside it`) and lists close matches; an ambiguity lists the candidates. Results print each node as its shortest pattern next to its `path:`: misses, ambiguities, `source-outline` (only when it says more than `kind name`), `source-find-definitions`, `source-find-references` (the call for an operator) and the edit result line (`= (pattern)` when the locator was something else). A line copied from a result (`(setf a 2)  path:3.4.3`) works as a locator.

Shorthand, still accepted: `defun foo`, `defmethod m (c t)`, `path:0.2.1`, `line:12[:col]`, `offset:N`, `hash:H`, `comment:N[-M]`, and string selectors (`defun foo//let`, `//defun x`, `defsystem "x"/:depends-on`, `defun f/@body`: `/` child, `//` any depth). 0.11.0 has no `[n]` or `~L`: use `(:nth N …)` and `(:near LINE …)`.

**`where` first / last.** On a role target without an index (`defun f/@body`), `first` inserts before the first body form, `last` after the last; with no body forms, right after the docstring, declarations or lambda list. `@args` and a `defclass` `@body` are the list itself. Any other target must be a list: `first` goes right after its head (before the second element), `last` after the last element, and an empty list takes the code inside. `move` takes the same, except into an empty list.

**Breaking change in 0.10.0.** `edit-replace`, `edit-insert`, `edit-delete`, `edit-structure`, `edit-rename-symbol`, `edit-add-export` and `edit-new-file` are gone, with no aliases: call `edit` with one item per operation, `op` set to the old tool's name without `edit-` (or the old `edit-structure` op), and the same other arguments. The `code` preset's `tools/list` fell from 5.3 KB to 3.3 KB; the op table and locator syntax are in the server instructions once.

**Breaking change in 0.5.0.** `edit-wrap`, `edit-splice`, `edit-raise`, `edit-slurp`, `edit-barf`, `edit-transpose`, `edit-move` and `edit-repair` are gone: call `edit-structure` with `op` set to `wrap`, `splice`, `raise`, `slurp`, `barf`, `transpose`, `move` or `repair` and the same other arguments.

Locators: `defun foo`, `defmethod print-object (my-class t)`, `path:0.2.1`, `line:12[:col]`, `offset:N`, `hash:H`, `comment:12[-14]` (the comment lines starting on line 12, through 14; `line:12` on a top-level comment gives the same block, and `source-outline` lists top-level comment blocks). Read-only tools carry `readOnlyHint`; tools that write files or run code carry no annotations (the MCP defaults: not read-only, destructive).

**Hybrid answers.** `source-outline`, `source-find-definitions` and `source-find-references` take `live: true`: the static answer is kept, and the connected image adds what only it knows (which definitions are loaded, macro-generated definitions, who-calls / who-references through macros), marked `[image]`.

**Indentation.** Code that edits insert is re-indented in Emacs/SLIME style, as part of the forms around it (a replaced `labels` binding indents as one, `cond` clauses go 2 in), and a form inserted next to siblings on their own lines gets its own line. The table is the standard one, plus the indentation hints the connected image sends, plus the `&body` position of every `defmacro` in the project. `loop` clauses in flush-left code indent as SLIME's `lisp-indent-loop` (0.7.6, lisp-source-protocol 0.2.9).

**Long output.** A result over 120 lines or 10,000 characters (four times that with `verbose`) is cut, for every tool, in one place. The client gets the head and the tail (errors and summaries come last) and a note naming a stored id such as `o3`. `output-read` with that id reads the rest: `offset`/`limit` page through it, and `grep` (`|` separates alternatives, `context` lines around each match) returns only the matching lines. The same text is at `lisp-output://{id}`, `…/lines/{start}-{end}` and `…/grep/{+pattern}`, so a long build log or test run costs tokens only for the part asked for. The last 64 outputs are kept. Lines over 2,000 characters are cut in returned text, around the match for `grep`. Limits: `--max-output-lines`, `--max-output-chars`, or `LISP_MCP_MAX_OUTPUT_LINES`, `LISP_MCP_MAX_OUTPUT_CHARS` and `LISP_MCP_OUTPUT_STORE_SIZE`.

**`expected_hash` forms.** An edit takes `source-read`'s 16-hex-digit file hash or a whole-file `sha256:<64 hex>` digest, the one agent-tools' `read`, `write` and `edit` return. A sha256 digest is compared with the file's bytes on disk (cl-stack-pathlib's `octets-hash`, the same check agent-tools makes); a mismatch reports the file's sha256 now. Any other value is refused with a message naming the two forms, not as a stale file (0.7.7).

**Edits that miss say what to do next.** A locator that matches nothing lists the close definitions with their paths, or how many forms or lines the file has. Each close match starts with its exact locator in quotes (`"defun frob"  path:3, line 12`); such a line pasted back as a locator reads the quoted part. A locator with text after it (`path:7 L18`) is refused, not cut short (0.9.0). A stale `expected_hash` shows the form as it now reads and the hash to retry with. It also says when the new code is already in the file, so the edit may already be applied. `compile: true` on an edit compiles the changed top-level forms in the live image and appends the compiler notes.

**Terse by default.** Output is short unless a call passes `verbose: true` (or the server runs with `--verbose` / `LISP_MCP_VERBOSE=1`). Terse mode drops the next-step hints, shows 4 backtrace frames instead of 12 in a debugger report, reports a written edit as `(+a -b lines)` instead of its diff (dry runs always show the diff), and drops Rove's passing assertions from `repl-run-tests`/`repl-load-system`, so failures, test names and the summary are what come back. Only the tools with a verbose form (`edit-*`, `repl-eval`, `repl-compile`, `repl-load-system`, `repl-run-tests`, `debug-*`, `inspect*`) carry the argument.

**Long runs become jobs.** `repl-eval`, `repl-compile`, `repl-load-system`, `repl-run-tests`, `debug-invoke-restart` and `debug-step` run in a worker thread. The call waits up to its `timeout` (60 s; 300 for `repl-load-system`, 600 for `repl-run-tests`). If the work takes longer, the evaluation keeps running in the image and the call returns at once: "still running as job jN; do not start another copy …". When the job ends the server tells subscribers of `lisp-job://jN` (`resources/updated`), sends a log message (logger `lisp-mcp/jobs`) only to a client that set a level with `logging/setLevel` (0.22.0, #117), and keeps the result, cut to the output limits like any result (a long one gets an `oN` id). `job-status` reads it, `job-wait` blocks for at most 300 s, `job-list` lists jobs, `job-cancel` interrupts the evaluation (`repl-interrupt`), and the job then reports the debugger state. A call with the same tool and arguments (`timeout` and `verbose` aside) as a running job does not start a second copy: it returns that job's id. An error in the worker is transferred to the call still waiting, or recorded as the job's failure. Over HTTP neither reaches the client outside a request; `job-wait` and `job-status` always work. A job whose result is a debugger (its request waits there for a restart) ends in state `debugger`, and its message says "is in the debugger" and to answer with `debug-invoke-restart` (0.9.0). `job-wait` returns once the job is reported.

**Lenient arguments.** `"false"` and `"20"` for booleans and integers, and `expectedHash` or `expected-hash` for `expected_hash`, are accepted (mcp-protocol `repair-tool-arguments`).

**Channels (Slynk).** `repl-channel-open` starts another REPL in the image with its own thread, package and value history. `repl-eval` with `channel` prints each value with its `#v<entry>:<index>` reference, which later code can use; `inspect-history` inspects one.

## Sessions that are not Lisp (0.8.0)

The image tools also drive Python, Node.js (or a browser page), a shell and PowerShell. They use the same `repl-protocol` API (0.4.1) through its other backends.

| `backend` | Needs | System | `repl-spawn` | `repl-connect` |
|-----------|-------|--------|--------------|----------------|
| `slynk` (default), `swank` | SBCL (`ros`) | comes with lisp-mcp | yes | `port` |
| `python` | `python3` 3.9+ | [`repl-backend-python`](https://github.com/egao1980/repl-backend-python) | yes; `command` picks the interpreter (`uv run python`) | `port` + `token` of a running helper |
| `node` | `node` | [`repl-backend-cdp`](https://github.com/egao1980/repl-backend-cdp) | yes | `url`: the `ws://…` URL that `node --inspect` prints |
| `page` | Chrome, Chromium or Edge with `--remote-debugging-port` | same | no | `url`: the page's or the browser's `ws://…` URL |
| `shell` | bash, zsh or sh | [`repl-backend-shell`](https://github.com/egao1980/repl-backend-shell) | yes; `program` picks the shell (`zsh`, `sh`, a path) | no |
| `powershell` | `pwsh` 7, or Windows PowerShell 5.1 | [`repl-backend-powershell`](https://github.com/egao1980/repl-backend-powershell) | yes; `command` picks the program | `port` + `token` |

- **The four systems are optional.** lisp-mcp does not depend on them. It looks one up when a call asks for it and loads it then. When it is not installed, the tool error names the system. Install it next to lisp-mcp (with cl-repo: an install root, as `swank` and `slynk` are).
- **Capabilities.** A runtime does what it can. `repl-list` (and `repl://connections`) shows language, implementation, version, context and the capability list of each connection. A tool the runtime cannot do answers a tool error such as `repl-xref needs the capability xref, which python-1 (python) does not have. It offers: eval, output, …`.
- **`context`.** Tools that take `package` also take `context`: a package in Lisp, a module in Python, an execution context in JavaScript, a directory in a shell, a module or a directory in PowerShell. It holds for that one call.
- **Errors.** Python, Node.js and PowerShell 7 stop at an error like a Lisp image: `repl-eval` returns the debugger state, and `debug-backtrace`, `debug-frame-locals`, `debug-eval-in-frame` and `debug-invoke-restart` work on it. A shell has no debugger: the value of `repl-eval` is the exit status.
- **`repl-trace`.** `{"function": "add"}` traces one function, no `function` traces everything where the runtime can, `"on": false` stops. Python, Node.js, shells and PowerShell send trace entries as events; they come back under `Trace:` with the next result of that connection (the last 200). In a Lisp image this is `cl:trace`, and the entries are in the evaluation's output.
- **Lisp only.** `repl-run-tests` (it runs `asdf:test-system`), `repl-compile` with a `locator`, `live: true` on the source tools and `compile: true` on the edit tools. On another session they say so. `repl-compile` without a locator checks and loads the whole file in any runtime, and `repl-load-system` imports a module or loads a script.
- **Backend floors.** Python needs `repl-backend-python` 0.1.2 or newer, Node.js and a page `repl-backend-cdp` 0.1.1 or newer. An older one is refused with a tool error that names both versions. Before those versions a read tool could run code: a Python look-up imported a `context` module that was not loaded, and a Node.js look-up evaluated its name as an expression.
- **Read tools that can run user code.** The look-up tools (`repl-describe`, `repl-documentation`, `repl-arglist`, `repl-apropos`, `repl-complete`, `repl-find-definitions`, `repl-macroexpand`) are read tools: they carry `readOnlyHint` and never ask. On a Lisp image they read. On the other runtimes some of them can run code the session already holds (never code given in the call). As measured with the backend versions named:

  | Runtime (backend) | What a read tool can run |
  |---|---|
  | Python (`repl-backend-python` 0.1.2) | No import: a `context` that is not loaded is a tool error. A dotted name is resolved with `getattr`, so a property or `__getattr__` on the way runs (`repl-describe`, `-documentation`, `-arglist`, `-find-definitions`). `repl-describe` prints the value with `repr` (`__repr__`). `repl-complete` on `obj.` calls `__dir__` and `__getattr__`. `repl-arglist` reads `__signature__`. `repl-apropos` runs nothing. |
  | Node.js, page (`repl-backend-cdp` 0.1.1) | `symbol` and the part of `prefix` before the last dot must be a name path (`a.b.c`); an expression is a tool error and nothing is sent. The name is read with V8's side-effect check on: a getter or proxy trap that would change something is a tool error ("getting X would run code"), and a proxy is refused. A getter that changes nothing still runs. An object is described without calling its getters. `repl-apropos` and a prefix without a dot read global names only. |
  | bash, zsh, sh (`repl-backend-shell` 0.2.0) | `context` is entered in a subshell with the builtin `cd`: a `cd` function, `chpwd`, `PROMPT_COMMAND` and an `EXIT` trap do not run, and the session's directory does not change. A `DEBUG` trap the session set runs on every look-up (in zsh an `ERR` trap too). bash look-ups call `type`, `help` and `compgen` by name, zsh ones `sort`: a session function with that name runs instead. `repl-macroexpand` expands variables and globs in a subshell and refuses command substitution. |
  | PowerShell (`repl-backend-powershell` 0.1.0) | `context` never imports. `repl-find-definitions`, `repl-describe`, `repl-documentation` and `repl-arglist` on a command of a module that is installed and not loaded make PowerShell auto-load the module (its code runs). `repl-describe` of a variable and `repl-complete` past a `ScriptProperty` (`$o.Boom.`) run the property's script. `repl-complete` on a parameter value runs a registered argument completer. `repl-apropos` and `repl-complete` on a command name run nothing. |

  `inspect` with code, `repl-eval` and the other code tools run code by design and are write tools. A caller that treats read tools as safe (an observe mode, auto-approval) should keep that in mind for sessions that are not Lisp.
- **`repl-connect` to a page needs the full `ws://` URL.** Host and port alone are not enough for the inspector.
- **Tool list by connection (0.14.0).** See below.

## Which tools are listed (0.14.0)

`tools/list` shows a tool when some live connection can run it ([#43](https://github.com/egao1980/lisp-mcp/issues/43)).

- **The rules are a Datalog program** (`logic-protocol` + `logic-backend-datalog`, `src/visibility.lisp`). Facts: `tool`, `needs` (the capability of each `repl-protocol` function the tool calls, from `define-tool :needs`), `lisp-only` (`repl-run-tests`), and per connection `connection`, `capability` (`repl-capabilities`) and `language`. 0.25.0 adds `needs-image` (what a tool needs of the image itself: the `ui` tools need `ui-protocol`, `ui-capture` also a run that can capture) and, per connection, `image-has` (what the image answered when the server last asked it; see [UI tools](#ui-tools-0250-148)).
- **A tool is listed** when it needs nothing of a connection, or when one connection has every capability it needs (and is a Lisp image, for a Lisp-only tool; and its image has what the tool needs of it). Two connections with half each do not count.
- **No connection** (`live`): the 16 tools that need none: `source-*`, `edit`, `output-read`, `repl-spawn`, `repl-connect`, `repl-list`, `repl-disconnect`, `job-*`.
- **Changes.** `repl-spawn`, `repl-connect` and `repl-disconnect` update the facts. When the listed tools change, the server sends `notifications/tools/list_changed` (the `tools.listChanged` capability is declared).
- **Dead images (0.14.2).** An image that exits or drops its socket loses its facts at once, so its tools leave the list (with `list_changed`). Swank and Slynk say so through repl-protocol 0.6.0's `:closed` event; for any backend, a call that fails with `repl-connection-error` on a closed connection does the same. The connection stays in `repl-list` as `DEAD: <reason>` until `repl-disconnect` removes it.
- **Why is a tool hidden?** `repl-list` names the hidden tools. `repl-list {"tool": "repl-xref"}` says why, from the program's proof: `repl-xref is hidden: it needs xref.` then one line per connection (`python-1: no xref`). For a `ui` tool: `ui-list is hidden: it needs eval, ui-protocol, a Common Lisp image.` and `slynk-1: no ui-protocol 0.3.0 or newer loaded`.
- **A hidden tool can still be called** (clients cache lists). It answers as before: the capability error, or "No live image".
- **`--tool-list MODE`** (or `LISP_MCP_TOOL_LIST`): `all` (every tool always; the executable's default since 0.17.0), `live`, `all-until-connected` (every tool until the first connection, then as `live`). `make-lisp-mcp-server` and `make-lisp-tools` take `:tool-list` (default `live`).
- **Why `all` for the executable (0.17.0, [#82](https://github.com/egao1980/lisp-mcp/issues/82), [#83](https://github.com/egao1980/lisp-mcp/issues/83)).** Claude Code tells its agents that tools which leave the list are gone (`mcp__lisp-image__* no longer available`): after the last image disconnected, agents took the server for dropped. And a running subagent does not get tools that `list_changed` adds, so after its own `repl-spawn` it never saw `repl-eval`. With `all`, a tool no connection can run answers with a tool error (`No live image: call repl-spawn …`, or the capability it lacks). Pass `--tool-list live` for a client that honours `list_changed`.
- **The agent tool source** (`lisp-mcp/agent`) lists the same way: `list-agent-tools` gives the tools `tools/list` would show, at each step; `tool-executable-p` still covers every offered tool.
- **Cost** (SBCL 2.6.11, arm64): loading `logic-protocol` and `logic-backend-datalog` from fasls 16 ms; building the program (88 facts, 10 rules; 0.25.0: 114 facts, 12 rules) 0.15 ms; a connect or disconnect 0.14 ms; a `tools/list` query 0.02 ms.

## UI tools (0.25.0, [#148](https://github.com/egao1980/lisp-mcp/issues/148))

The `ui` group drives [ui-protocol](https://github.com/egao1980/ui-protocol) programs running in the connected image: list the runs, read a run's tree, find a control, act on it, wait for a change. They are the MCP side of ui-protocol's agent access (cl-stack `docs/capabilities/ui.md`, "Agent access"). The tools call ui-protocol's exported functions by name in the image; lisp-mcp has no dependency on it.

| Tool | Arguments | Calls | Result |
|------|-----------|-------|--------|
| `ui-list` | | `ui-runs` | one line per live run: name, title, backend, state, access; `No live UI runs` |
| `ui-tree` | `run`, `path` (the root), `depth` | `ui-tree`, `ui-tree-text` | the outline, one node per line: `button "+" [main inc]`. `verbose: true`: the nodes as plists, with `:actions` and all the state |
| `ui-find` | `run`, `role`, `name` (exact), `contains` (part of the name, any case), `class`, `within` (a path) | `ui-find` | one line per match: the path, then role, name and flags; `No match` |
| `ui-act` | `run`, `path`, `action`, `value` | `ui-act` | the op count, the `changed` and `closed` paths, then the outline of each changed subtree |
| `ui-wait` | the `ui-find` criteria, `timeout` (seconds, default 10) | `ui-wait-for` | the matches as `ui-find` prints them; a timeout is a tool error that says `timed out` |
| `ui-capture` | `run`, `path` | `ui-capture` | the capture (see below) |

- **`run`** is a run's name. It may be left out when the image has one live run. With several, or with a name that is not live, the answer is a tool error that lists the live runs.
- **A path is a JSON array of keys**, strings or integers, as in `["main","items",2,"remove"]`. `ui-find`, `ui-wait` and `ui-act` print paths in exactly this form, so a line of a result is the `path` of the next call. This is the presentation: two controls with the same role and name differ by path, and acting on a path whose node is gone answers `missing`. The outline prints the same keys in brackets, `[main items 2 remove]`.
- **`action`** is one of `click`, `change`, `toggle`, `select`, `sort`, `page`, `activate`, `submit`, `choose`, `cancel`, `dismiss`, `close`, `focus`. **`value`** is the action's one value: a string, a number, `true` / `false`, or an array of strings (the file names of `choose`).
- **`role`** is the role's name (`button`). **`class`** is a class name read in `stack-ui` (`select-input`) or with its package (`my-app:gauge`); nothing is interned.
- **Not actionable.** `ui-not-actionable` is a tool error (`isError`): the action, the path, the run and the reason word (`missing`, `hidden`, `disabled`, `no-handler`, `denied`, `unsupported`). For `denied` the text ends with what `policy-explain` says about the decision. The server never invokes `use-value` or `skip-action`, and never retries with another access level: the run's policy decides.
- **Needs approval.** When the run's policy answers `:ask`, `ui-act` signals `ui-action-needs-approval`. The first time, the server invokes `deny`, so nothing happens, and asks the person through MCP elicitation: the `tools/call` result is `input_required` with one input request, id `approve`, method `elicitation/create`, whose params are a JSON object with a `message` naming the caller, the action, the path and the run. The client calls again with `inputResponses`; `{"approve": {"action": "accept"}}` runs the action with the `approve` restart, anything else is a tool error that says `declined`. A session on a protocol version without input requests (`2025-11-25`) cannot be asked: the answer is a tool error that says `needs approval` and that nobody could be asked. An agent cannot approve its own action: `ui-act` has no argument for it.
- **The caller.** `stack-ui:*ui-agent*` is bound around every call to the MCP client's name (`clientInfo.name` of `initialize`; `lisp-mcp` for a session that never sent one), so ui-protocol's log line and `*ui-event-origin*` handlers name who acted.
- **A run nobody drives.** A run whose UI thread has ended (a headless run made by one `repl-eval`) cannot answer: the tools say so at once (a tool error naming the UI thread), they do not wait for it.
- **`ui-capture`** needs a backend with the `:capture` capability; elsewhere it is the `unsupported` tool error. Image content (0.32.0, [#151](https://github.com/egao1980/lisp-mcp/issues/151)):
  - A capture that is an `image-protocol` image (`stack-image:image-p` in the image) is encoded as PNG in the image, with `stack-image:encode-image`, by whatever backend the image has loaded (`image-backend-lisp`, `image-backend-stb`). The result is two blocks: the text line `Captured <path>: <W>x<H> PNG, <N> bytes`, then an MCP image block (`"type": "image"`, `"mimeType": "image/png"`, `"data"` base64). Clients without image support still have the text line.
  - No PNG encoder in the image (an `image-error` from `encode-image`): the text line says so with the condition's text, there is no image block and it is not a tool error.
  - Any other capture (a string, …) is printed as before.
  - `define-tool` (internal): the body returns text as before, or text and, as a second value, a list of extra content blocks (JSON objects), sent after the text block. Only the text is cut to the output limits; blocks go whole. A call that turns into a job keeps its text only.
- **Listed when they can run.** The `ui` tools are listed (`live`) once a connected Lisp image has `ui-protocol` 0.3.0 or newer loaded, and `ui-capture` only while a live run's backend has `:capture`. The server asks the image when the connection is made, after `repl-load-system`, `repl-eval`, `repl-compile` and `repl-run-tests` on it, and on every `ui-list`; a change sends `notifications/tools/list_changed`. Called on an image without ui-protocol, a `ui` tool is a tool error that names `ui-protocol`.
- **Resource `lisp-ui://{run}/tree`**: the outline of the run's whole tree, in the session's default connection (else in the one connection whose image has a run of that name). Subscribe to be told when it changes: the server watches the run with `ui-watch` while a session is subscribed and sends `notifications/resources/updated` after a commit, whoever caused it (a user, a timer, an agent, this server's `ui-act`). Commits that land together may share one notification. (Not `ui://`, which MCP Apps uses.)
- **Group.** `--tools ui`; `ui` is part of the `image` and `all` presets, after `inspect`.

```text
ui-find {"run": "counter", "role": "button", "name": "+"}
  ["main","inc"]  button "+"
ui-act {"run": "counter", "path": ["main","inc"], "action": "click"}
  click ["main","inc"] in counter: 2 ops
  changed: ["main","count"] ["main","dec"]
  text "Count: 1" [main count]
  button "-" [main dec]
ui-act {"run": "counter", "path": ["main","dec"], "action": "click"}     (a read-only run)
  Not actionable: click ["main","dec"] in counter: denied
  Decision: forbid. …
```

## Resources and notifications

| URI | Content |
|-----|---------|
| `lisp-source:///{+path}` | outline of a project file (path completion supported) |
| `repl://{connection}/output` | output the image sent outside eval results; subscribe for updates |
| `repl://{connection}/debugger` | innermost debugger level, or "Not in the debugger"; subscribe for updates |
| `repl://connections` | live connections |
| `lisp-ui://{run}/tree` | outline of a ui-protocol run's tree; subscribe for updates (see [UI tools](#ui-tools-0250-148)) |
| `lisp-output://{id}` (`/lines/{start}-{end}`, `/grep/{+pattern}`) | stored text of a result that was cut short |

Image output and debugger entries are also sent as log messages (`notifications/message`, logger `repl/<connection>`), but only once the client has set a level with `logging/setLevel`, and then filtered by that level (0.19.2). Without it they reach only the `repl://` resources. Project scans, `repl-load-system`, `repl-run-tests` and whole-file `repl-compile` report progress when the request has a `progressToken`. On stdio, notifications can arrive at any time. Over HTTP they travel in the SSE response of the request that caused them; output outside a request is not delivered there.

**Interactive restarts (0.9.1, repl-protocol 0.5.0).** A restart that prompts (SBCL's `USE-VALUE` on an undefined function) no longer hangs: on Swank the prompt reads end of file (a level-2 debugger), on Slynk it reads NIL. To give a value, call `(invoke-restart 'use-value …)` with `debug-eval-in-frame`. lisp-source-protocol 0.2.10 makes an overflowing number (`1d999`) a reader error on its token.

**Eval in a debugger's thread (0.16.0, repl-protocol 0.8.0).** The debugger report names its thread: `DEBUGGER level 1 (thread 5): …`. `repl-eval` with `thread: 5` runs the code in that thread, inside the pending debugger, with its dynamic bindings; the debugger stays. Use it where `debug-eval-in-frame` cannot see a binding. Swank and Slynk only; ignored with `channel`.

**One bad file does not fail the others (0.9.0).** Project-wide scans (the package model for lint, find-definitions, find-references, indentation) skip a project file that was deleted after the listing or cannot be read (a float token that overflows, no permission), and `source-check` / `source-find-*` add a note naming it.

**macOS (0.9.0).** `main` and `roswell/lisp-mcp.ros` clear the Mach task exception ports an editor with a crash reporter (Zed) hands its children, so SBCL's `brk` traps reach it as signals and the server does not spin; spawned images inherit the cleared ports.

Output from other threads of a spawned image goes to the image's own log, not to the client. It reaches `repl://…/output` for an attached SLIME/Sly session whose REPL redirects global output.

## Agent tool source (lisp-mcp/agent)

`lisp-mcp/agent` (0.8.0) offers the same tools to an `ai-agent-protocol` agent in-process, with no MCP hop: `(make-lisp-tools :root dir)` is a tool source. `:tools` is `:all` (the default) or a list of tool names; an empty list offers no tool (0.9.0). Code-taking tools get permission resources from `lisp-mcp:form-resources`, a static scanner (`lisp:pure`, `lisp:reads`, `lisp:defines`, `lisp:mutates`, `lisp:package`, `lisp:io`, `lisp:read-eval`, `lisp:calls`, `lisp:*`); `:mode :observe` is a read-only image mode. An observe `repl-connect` leaves the image owner's connection the default for debuggers of background threads, so the observer does not take them (0.9.0). Since lisp-mcp/agent 0.16.0 ([#160](https://github.com/egao1980/lisp-mcp/issues/160)) one `policy-protocol` policy decides whether a call is allowed, asked about (`tool-needs-approval-p`) or refused in observe mode, and which tools an observe source offers. `observe-mode-refused-explanation` gives the decision's explanation: the deciding rule (`observe-code-repl-eval`, `observe-write-tool`), resource and condition. Image events (H4b): a debugger entry outside a tool call (a background thread, a timer) and the end of a detached job become `image-event`s, queued on the source and passed to `:on-image-event`; `post-image-events` puts them into an agent run's inbox as `<lisp-image-event>` user turns, and the agent answers with `debug-invoke-restart` under the same `restart:<name>` rules. Spec: [cl-stack lisp-agent-tools.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/lisp-agent-tools.md).

**Other runtimes through the tool source (0.8.0).** `repl-spawn {"backend": "python"}` (or `node`, `shell` with `program`, `powershell`) works as in the server, with the same capability errors, `context`, `repl-list` and `repl-trace`. Permissions differ, because code for such a session is not Lisp and the form scanner cannot read it:

- `repl-eval`, `debug-eval-in-frame`, `debug-return-from-frame` and `inspect` with code give one resource, `session:<language>:eval` (`session:python:eval`, `session:javascript:eval`, `session:shell:eval`, `session:powershell:eval`). It is never observe-safe: such a call always asks, and `:mode :observe` refuses it.
- `repl-load-system` gives `session:<language>:load:<name>`; `repl-compile` gives the file and `session:<language>:eval`.
- `repl-spawn` gives `image:spawn` for Swank and Slynk and `image:spawn:<backend>` for the others.
- `repl-connect` gives `image:<host>:<port>` for Swank and Slynk, `image:<backend>:<host>:<port>` for `python` and `powershell`, and `image:<backend>:<url>` for `node` and `page`.
- `repl-trace` is an approval tool.
- The look-up tools give no resource and do not ask, also on these sessions. See "Read tools that can run user code" above for what they can still touch.
- An error stop inside a tool call is that call's result, as in a Lisp image. A detached job's end is a `:job` image event.

**Resource names (0.12.0, breaking).**

- Session code is `session:<language>:eval` (was `<language>:eval`), a load `session:<language>:load:<name>` (was `<language>:load:<name>`). A Lisp scan resource such as `lisp:calls x:eval` no longer matches a `*:eval` rule ([#48](https://github.com/egao1980/lisp-mcp/issues/48)). Rewrite rules: `python:eval` → `session:python:eval`, `*:eval` → `session:*:eval`.
- An attach to a session that is not Lisp names its backend: `image:python:127.0.0.1:5000`, `image:node:ws://…` (was `image:127.0.0.1:5000`, `image:ws://…`). Rules can tell it from a Swank or Slynk attach, which stays `image:<host>:<port>` ([#47](https://github.com/egao1980/lisp-mcp/issues/47)). Match the backend with `image:python:*:*`: that pattern needs host and port, so it does not match a Lisp attach to a host named `python`.

**Connection info (0.12.0).** `(lisp-tools-connection-info tools &optional connection)` gives what a connection says about itself as a plist, with no text to parse: `:name`, `:language` (`:common-lisp`, `:python`, …), `:implementation`, `:version`, `:pid`, `:context`, `:capabilities`, `:spawned`. No such connection → NIL; a closed one is `(:name n :closed t)`, a stopped image `(:name n :spawned t :stopped t)` ([#46](https://github.com/egao1980/lisp-mcp/issues/46)).

**In-process interface (0.31.0, [#153](https://github.com/egao1980/lisp-mcp/issues/153)).** `lisp-mcp/agent` is another system, so it uses only what `lisp-mcp` exports, with no `lm::`. `lisp-mcp` exports, each with a docstring:
- catalog: `tool-catalog`, `find-tool`, `tool-def-name` / `-description` / `-schema` / `-group` / `-annotations`, `tool-schema`, `served-handler`, `visible-tool-names`, `image-tools-p`, `group-on-p`, `server-instructions`, `*server*`
- state: `make-state`, `close-state` (new), `state-lock`, `state-jobs`, `state-tool-groups`, `state-entries`, `state-default-connection`, `state-connection-hook`, `state-job-hook`
- connections: `find-connection`, `connection-named`, `entry-name`, `entry-connection`, `registered-name`, `connection-language`, `note-connection-language`, `lisp-connection-p`, `disconnect-connection`, `remove-connection`, `process-stopped-p`
- jobs: `job-id`, `job-state`, `job-summary`, `job-end-phrase`, `job-seconds`, `job-result`, `job-connection`, `job-connection-of`, `job-running-p`, `job-interrupt-thread`
- arguments and conditions: `arg`, `arg-string`, `arg-int`, `arg-bool`, `bad-argument`, `lisp-mcp-error`
- source and debugger text: `read-project-file`, `locate-in`, `render-debugger`, `*verbose*`, `*terse-frames*`

`(close-state state)` clears the connection and job hooks, interrupts running jobs, and disconnects and removes every connection, killing spawned images; attached images keep running. A wire error on one connection does not stop the rest. It is idempotent and returns NIL. `close-lisp-tools` calls it.

## lisp-check: lint and format from the shell (lisp-mcp/check, 0.13.0)

`source-check` and the edit tool's re-indenter as a command for the shell and CI. The system `lisp-mcp/check` loads only the static layer (lisp-source-protocol, no MCP, Swank or HTTP).

```bash
lisp-check check  [--rules R,R|none] [--json] PATH...
lisp-check format [--check | --write] [--diff] [--json] PATH...
```

- PATH is a file or a directory: its `.lisp` and `.asd` files, hidden directories, `.cl-repository` and `.qlot` skipped.
- `check`: reader errors, paren imbalances and the lint rules (`unused-variable`, `missing-in-package`, `undefined-export`, `missing-docstring`, `asd-missing-component`; all by default). Lint sees the packages of every file given. One line per finding, `file:line:column: severity: message [rule]`; `--json` gives `{"files": N, "findings": [{"file", "line", "column", "severity", "rule", "message"}]}`.
- `format`: re-indents every top-level form as the edit tool does (standard table plus the macros the files define). `--check` (the default) lists files that would change, `--diff` shows how, `--write` saves them. Comments and the text between forms are kept; a file with reader problems is skipped. Formatting is idempotent.
- Exit status: 0 clean, 1 findings / unformatted or skipped files, 2 bad command line, 3 `lisp-mcp/check` cannot load (a dependency ASDF does not find).

Run it with `cl-repo run -- ros +Q -- roswell/lisp-check.ros check src/` (plain `ros +Q` sees no cl-repo install and exits 3), or from any image: `(lisp-mcp/check:run '("check" "src/"))` returns the exit status, `lisp-mcp/check:main` exits with it.

**CI step.** In a project CI (the canned workflows' `cl-repo` call, [cl-repository](https://github.com/egao1980/cl-repository)):

```yaml
  lint:
    runs-on: ubuntu-latest
    steps:
      - uses: actions/checkout@v5
      - uses: egao1980/cl-repository/.github/actions/setup-lisp@main
      - name: lisp-check
        shell: bash
        run: |
          cl_repo() {
            CL_REPOSITORY_CLIENT_DIR="$CL_REPOSITORY_DEST" \
              ros +Q -- "${CL_REPOSITORY_CLIENT_DIR%/}/roswell/cl-repo.ros" "$@"
          }
          cl_repo install lisp-mcp:0.15.3   # the version to lint with
          cl_repo load lisp-mcp/check       # its own dependencies (diff-protocol, json-*)
          cl_repo ros -e '(asdf:load-system "lisp-mcp/check")' \
            -e '(lisp-mcp/check:main :args (list "check" "src/"))'
          cl_repo ros -e '(asdf:load-system "lisp-mcp/check")' \
            -e '(lisp-mcp/check:main :args (list "format" "--check" "--diff" "src/"))'
```

- A failure fails the step (#70). The client (cl-repository 0.33.0+) turns the debugger off when stdin is not a terminal, so a load error exits 1. With an older client the debugger read EOF and the step passed: put `-e "(sb-ext:disable-debugger)"` first on each `ros` line.
- `install` (0.33.0+) also installs `lisp-mcp`'s dependencies; `load lisp-mcp/check` adds the check system's own. Before 0.33.0, `install` fetched `lisp-mcp` alone.
- `format --check` exits 1 when a file would change; `format --diff` alone only shows it.

lisp-mcp lints itself this way (0.14.1): the `lint` job in `.github/workflows/test.yml` runs `check` and `format --check` with this checkout's `lisp-mcp/check`. Its sources are formatted with lisp-source-protocol 0.4.1, which keys learned `&body` macros by home package, so the edit tool and `format` agree.

## Test

```bash
cl-repo test   # spawns SBCL+Slynk and SBCL+Swank images
```

The runtime tests (`tests/runtimes-test.lisp`) spawn Python, Node.js, bash, zsh and PowerShell through the tool handlers. Each runs when its program is on `PATH` and its backend system is installed, and is skipped with the reason otherwise. They print every call and its answer.

`lisp-debugger-after-other-runtimes` (#49) spawns each installed runtime, then a Lisp image, and asks for `(/ 1 0)`'s debugger state within 90 s. Its stdio twin (#61) runs the real server as a child process (`main` over stdio, with this image's ASDF registry and fasls) and drives it with mcp-backend-stdio's client. Its shell session is zsh, else bash, else sh.

The suite covers every layer in process, both transports end to end (stdio stream, HTTP app with SSE), resources, progress and log notifications, and live sessions against both backends.

## License

MIT
