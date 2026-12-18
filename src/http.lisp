(in-package #:lisp-mcp)

;;; #118: one long-lived server over Streamable HTTP for every client session.
;;; Loaded with lisp-mcp/http. See the README section "One server for every
;;; session".

(defun serve-http (server &key (host "127.0.0.1") (port 7391) (path "/mcp") token
                            (session-timeout 3600) orphan-timeout)
  "Serve SERVER (MAKE-LISP-MCP-SERVER) over Streamable HTTP on HOST:PORT at
PATH; GET /health answers \"lisp-mcp VERSION\". TOKEN (a string, or NIL for
none): every MCP request needs Authorization: Bearer TOKEN, else 401. A
Lisp-Mcp-Root header narrows the session's root (403 when it is not a
directory inside the server's root). Host / Origin are guarded (403).
SESSION-TIMEOUT: seconds an idle MCP session lives. ORPHAN-TIMEOUT: seconds
the images of an ended session wait to be adopted before they are stopped
(NIL: kept). → the http-server-protocol server; HTTP-SERVER-PROTOCOL:STOP ends it."
  (declare (ignore server host port path token session-timeout orphan-timeout))
  (error "serve-http: not built yet (#118)"))
