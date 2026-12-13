(in-package #:lisp-mcp)

(defun parse-cli (args)
  "Plist from --key value / --flag arguments."
  (loop with out = '()
        while args
        do (let ((a (pop args)))
             (unless (and (> (length a) 2) (string= "--" a :end2 2))
               (error 'bad-argument :message (format nil "Unexpected argument ~A" a)))
             (let ((key (intern (string-upcase (subseq a 2)) :keyword)))
               (push key out)
               (push (if (and args (not (string= "--" (first args) :end2 (min 2 (length (first args))))))
                         (pop args)
                         t)
                     out)))
        finally (return (nreverse out))))

(defvar *http-server* nil
  "The http-server-protocol server MAIN started for --transport http, while it runs.")

(defun wait-for-http-server (server &key (poll 0.5))
  "Block while SERVER runs; stop it when the wait ends, also on an interrupt
(C-c, SIGINT) or a process exit (SIGTERM). → NIL"
  (unwind-protect
       (handler-case
           (loop while (uiop:symbol-call "HTTP-SERVER-PROTOCOL" "RUNNING-P" server)
                 do (sleep poll))
         #+sbcl (sb-sys:interactive-interrupt () nil))
    (uiop:symbol-call "HTTP-SERVER-PROTOCOL" "STOP" server)
    (setf *http-server* nil))
  nil)

(defparameter *serving-specials*
  '(*state* *server* *default-verbose* *max-output-lines* *max-output-chars*
    *max-line-chars* *output-store-size*)
  "#90: specials the tool handlers read, passed to the stdio transport's
:bindings so its request threads see the serving thread's values.")

(defun main (&key (args (uiop:command-line-arguments)))
  "Entry point: lisp-mcp [--transport stdio|http] [--root DIR] [--host H] [--port P]
[--spawn slynk|swank|python|node|shell|powershell] [--attach HOST:PORT] [--backend slynk|swank]
(--attach backend: default slynk, *DEFAULT-BACKEND*)
[--max-output-lines N] [--max-output-chars N] (or LISP_MCP_MAX_OUTPUT_LINES / _CHARS)
[--verbose] (or LISP_MCP_VERBOSE=1): verbose output by default.
[--tools GROUPS] (or LISP_MCP_TOOLS): comma list of source, edit, output, repl,
debug, inspect, jobs, or the presets code (source,edit,output), image
(repl,debug,inspect,jobs,output) and all (the default).
[--tool-list live|all-until-connected|all] (or LISP_MCP_TOOL_LIST): which
tools tools/list shows (*TOOL-LIST-MODES*; default all, *SERVER-TOOL-LIST*)."
  (process-protocol:reset-inherited-exception-ports) ; #27, before anything traps
  (let* ((opts (parse-cli args))
         (root (or (getf opts :root) (uiop:getenv "MCP_PROJECT_ROOT") (uiop:getcwd)))
         (tools (let ((spec (or (getf opts :tools) (uiop:getenv "LISP_MCP_TOOLS"))))
                  (and (stringp spec) (plusp (length (string-trim " " spec))) spec)))
         (server (make-lisp-mcp-server :root root :tools tools
                                       :tool-list (or (getf opts :tool-list) (uiop:getenv "LISP_MCP_TOOL_LIST") *server-tool-list*))))
    (configure-output-limits :lines (getf opts :max-output-lines) :chars (getf opts :max-output-chars)
                             :verbose (getf opts :verbose))
    (alexandria:when-let ((backend (getf opts :spawn)))
      (let ((c (spawn-session (mcp:json-object "backend" backend))))
        (add-connection nil c :prefix backend)))
    (alexandria:when-let ((attach (getf opts :attach)))
      (let* ((colon (position #\: attach :from-end t))
             (c (repl:repl-connect (backend-named (getf opts :backend))
                                   :host (if colon (subseq attach 0 colon) "127.0.0.1")
                                   :port (parse-integer attach :start (if colon (1+ colon) 0)))))
        (add-connection "attached-1" c)))
    (if (string-equal (getf opts :transport "stdio") "http")
        (let ((host (getf opts :host "127.0.0.1"))
              (port (parse-integer (getf opts :port "3000"))))
          (unless (find-package "MCP-BACKEND-STREAMABLE-HTTP")
            (asdf:load-system "lisp-mcp/http"))
          (uiop:symbol-call "MCP-BACKEND-STREAMABLE-HTTP" "USE-STREAMABLE-HTTP-MCP-BACKEND")
          ;; the backend's serve returns once the listener runs: wait here, or the
          ;; process (a saved executable, the .ros script) ends with MAIN
          (setf *http-server* (mcp:mcp-serve server :host host :port port))
          (format *error-output* "~&lisp-mcp: listening on http://~A:~D/~%" host port)
          (finish-output *error-output*)
          (wait-for-http-server *http-server*))
        (progn
          (mcp-backend-stdio:use-stdio-mcp-backend)
          ;; #90: each request on its own thread (mcp-backend-stdio 0.4.0), so a slow
          ;; repl call does not hold source-read; the tools read these specials there
          (mcp:mcp-serve server :bindings *serving-specials*)))))
