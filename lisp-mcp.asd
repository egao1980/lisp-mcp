(defsystem "lisp-mcp"
  :version "0.38.0"
  :description "Common Lisp MCP server: static analysis, structural editing, live Swank/Slynk images"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("alexandria" "bordeaux-threads"
               (:version "lisp-source-protocol" "0.5.5")
               ;; 0.8.0: runtime-neutral sessions (capabilities, :context, trace)
               ;; 0.15.0 (#201): :readtable of repl-compile-string
               (:version "repl-protocol" "0.18.1")
               ;; image spawn (project-image-command) and the wire symbols
               "repl-protocol/swank-family"
               (:version "repl-backend-swank" "0.5.0")
               (:version "repl-backend-slynk" "0.5.0")
               (:version "process-protocol" "0.8.0")
               (:version "process-backend-uiop" "0.3.7")
               ;; 0.11.0: make-image-content
               (:version "mcp-protocol" "0.11.0")
               (:version "mcp-backend-stdio" "0.4.0")
               ;; #90: concurrent serve (0.4.0); 0.6.1 answers a handler's serious-condition
               ;; with -32603 and fixes the barrier at EOF
               (:version "rpc-backend-stdio" "0.6.2")
               ;; 0.7.7: expected_hash takes agent-tools' whole-file sha256 digest
               (:version "cl-stack-pathlib" "0.30.0")
               ;; 0.14.0 (#43): which image tools tools/list shows is a Datalog program
               (:version "logic-protocol" "0.8.0")
               (:version "logic-backend-datalog" "0.8.0")
               ;; 0.25.0 (#148): the ui tools print key paths as JSON arrays. Already
               ;; loaded through mcp-protocol; named here because tools-ui calls it
               (:version "json-protocol" "0.2.0")
               ;; 0.4.1: whole lines in the server log (#207)
               (:version "log-protocol" "0.4.1")
               ;; #157: the command line (typed options, env fallbacks, --help)
               (:version "cli-protocol" "0.3.0")
               (:version "cli-backend-clingon" "0.3.0")
               ;; #217: the code index on disk; sqlite 0.2.1.3 brings its library on every platform
               (:version "sql-protocol" "0.7.0")
               (:version "sql-backend-sqlite3" "0.2.4")
               (:version "sqlite" "0.2.1.3"))
  ;; repl-spawn images load swank / slynk with ASDF from where this image finds
  ;; them; the server never loads them, so they are install roots (cl-repo sync,
  ;; cl-repo run, cl-repo test), not dependencies.
  :properties (:cl-repo (:ci (:with ("swank" "slynk"
                                     ;; optional runtimes: looked up when repl-spawn asks
                                     "repl-backend-python" "repl-backend-shell"
                                     "repl-backend-cdp" "repl-backend-powershell"
                                     ;; #148: the ui tools call it by name in the image; the
                                     ;; tests load its headless backend and gallery there
                                     "ui-protocol"
                                     ;; #151: ui-capture encodes an image-protocol capture as PNG in the image;
                                     ;; the tests load this pure-Lisp encoder there
                                     "image-backend-lisp"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "state")
               (:file "cache")
               (:file "index")
               (:file "index-db")
               (:file "scan-forms")
               (:file "schema")
               (:file "render")
               (:file "notify")
               (:file "tools-source")
               (:file "tools-edit")
               (:file "inspectors")
               (:file "tools-repl")
               ;; 0.25.0 (#148): the ui tools; ui-image is their image side, sent as
               ;; text and never loaded here
               (:static-file "ui-image.lisp")
               (:file "tools-ui")
               (:file "output")
               (:file "jobs")
               (:file "visibility")
               (:file "idle")
               (:file "server")
               (:file "main"))
  :in-order-to ((test-op (test-op "lisp-mcp/tests"))))

(defsystem "lisp-mcp/http"
  :description "Streamable HTTP transport for lisp-mcp: one long-lived server for every client session (#118)"
  ;; #85: SERVE-HTTP runs mcp-backend-streamable-http's app on the stack's own
  ;; HTTP/1.1 server backend (io-socket, event-backend-libuv), not hunchentoot.
  ;; #177: 0.8.1's :authenticate (bearer-authenticator) checks the token
  :depends-on ("lisp-mcp" (:version "mcp-backend-streamable-http" "0.8.1")
               ;; #195: the Host / Origin guard, before the token and the root
               (:version "middleware-cors" "0.4.0")
               (:version "http-server-backend-async" "0.4.1")
               (:version "http-server-protocol" "0.9.0")
               ;; #192: on Windows an image does not keep a dead server's port bound
               (:version "io-socket" "0.16.1")
               ;; session ids: crypto-protocol's GENERATE-KEY reads OpenSSL's
               ;; RAND_bytes through cl-stack-ssl (the server backend loads it anyway).
               ;; No ironclad: too slow to load for a tool binary (tested).
               (:version "crypto-protocol" "0.11.0") (:version "cl-stack-ssl" "3.5.9.32"))
  :pathname "src"
  :components ((:file "http")))

(defsystem "lisp-mcp/check"
  :version "0.25.0"
  :description "lisp-check: reader check, lint and re-indent of Lisp sources for the shell and CI (compiler-style or JSON output, exit status)"
  :author "Nikolai Matiushev"
  :license "MIT"
  ;; the static layer only: no MCP, Swank or HTTP, so a CI step loads little
  :depends-on ("alexandria"
               (:version "lisp-source-protocol" "0.5.3")
               (:version "diff-protocol" "0.4.0")
               (:version "cl-stack-pathlib" "0.10.3")
               (:version "json-protocol" "0.2.0")
               (:version "json-backend-jzon" "0.2.0"))
  :serial t
  :pathname "src/check"
  :components ((:file "package")
               (:file "check")))

(defsystem "lisp-mcp/tests"
  :depends-on ("lisp-mcp" "lisp-mcp/http" "lisp-mcp/check" "json-protocol" "cl-stack-pathlib" "rove" (:version "rove-fixtures" "0.1.2") "usocket" "bordeaux-threads"
               "babel"
               "sql-protocol"
               ;; #118: the client side of the HTTP tests (the stack's own HTTP client)
               "http-protocol"
               "http-backend-async"
               "event-protocol"
               "event-backend-libuv"
               "http-server-protocol"
               ;; #61: the client end, to drive a child server over stdio
               (:version "mcp-protocol" "0.4.1") (:version "mcp-backend-stdio" "0.4.0"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "source-tools-test")
               (:file "readtable-test")
               (:file "heap-test")
               (:file "selector-tools-test")
               (:file "resource-test")
               (:file "transport-test")
               (:file "output-test")
               (:file "repl-tools-test")
               (:file "runtimes-test")
               ;; 0.14.0 (#43): uses runtimes-test's stdio helpers
               (:file "visibility-test")
               ;; #90: concurrent tool calls; uses the stdio and fake-connection helpers
               (:file "concurrency-test")
               ;; #87, #94: ECL, CCL, ABCL images (skipped when Roswell has none)
               (:file "other-lisps-test")
               (:file "jobs-test")
               (:file "groups-test")
               (:file "check-test")
               (:file "index-test")
               (:file "stability-test")
               ;; #117: nothing unasked reaches a client
               (:file "quiet-test")
               ;; #118: the single HTTP server
               (:file "single-server-test")
               ;; #148: the ui tools, against a spawned image with ui-protocol's headless backend
               (:file "ui-tools-test")
               ;; #151: ui-capture as image content; uses ui-tools-test's helpers
               (:file "ui-capture-test")
               ;; #157: the command line
               (:file "cli-test")
               ;; #93: the code index on disk; uses index-test's and cli-test's helpers
               (:file "index-cache-test")
               ;; #172: read-only roots; uses cli-test's helpers
               (:file "read-roots-test")
               (:file "idle-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))

(defsystem "lisp-mcp/agent"
  :version "0.18.0"
  :description "lisp-mcp's tools as an ai-agent-protocol tool source (no MCP hop), with form-scanner permission resources and an observe mode"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "lisp-mcp" "0.33.0")
               (:version "ai-agent-protocol" "0.25.3")
               (:version "llm-protocol" "0.5.0")
               (:version "json-protocol" "0.2.0")
               (:version "json-backend-jzon" "0.2.0")
               ;; #160: allow / ask / refuse of a tool call is one policy
               (:version "policy-protocol" "0.6.1"))
  ;; The live tests spawn images that load swank / slynk (see lisp-mcp).
  :properties (:cl-repo (:ci (:with ("swank" "slynk"
                                     ;; optional runtimes its tests spawn when they are installed
                                     "repl-backend-python" "repl-backend-shell"))))
  :serial t
  :pathname "src/agent"
  :components ((:file "package")
               (:file "conditions")
               (:file "source")
               (:file "events"))
  :in-order-to ((test-op (test-op "lisp-mcp/agent/tests"))))

(defsystem "lisp-mcp/agent/tests"
  :depends-on ("lisp-mcp/agent" "lisp-mcp" "ai-agent-protocol" "llm-protocol" "json-protocol"
               "mcp-protocol" "repl-protocol" "process-protocol" "alexandria" "bordeaux-threads" "event-protocol" "event-backend-libuv" "rove" (:version "rove-fixtures" "0.1.2"))
  :pathname "tests/agent"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "scan-test")
               (:file "construct-test")
               (:file "permissions-test")
               (:file "observe-test")
               (:file "live-test")
               (:file "agent-run-test")
               ;; H4b
               (:file "bridge-test")
               (:file "bridge-live-test")
               (:file "bridge-agent-test")
               ;; 0.8.0
               (:file "runtimes-test")
               ;; #153: the agent uses lisp-mcp's exports only
               (:file "interface-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
