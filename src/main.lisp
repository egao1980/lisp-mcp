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
         ;; #116: Ctrl-C on every Lisp process-protocol supports
         (process-protocol:user-interrupt () nil))
    (uiop:symbol-call "HTTP-SERVER-PROTOCOL" "STOP" server)
    (setf *http-server* nil))
  nil)

(defparameter *serving-specials*
  '(*state* *server* *default-verbose* *max-output-lines* *max-output-chars*
    *max-line-chars* *output-store-size*)
  "#90: specials the tool handlers read, passed to the stdio transport's
:bindings so its request threads see the serving thread's values.")

(defun open-server-log (file)
  "#117: with FILE (--log), the server's notes, and any stray text on stderr or
the trace stream, go to FILE (appended); nothing reaches a client console."
  (when (stringp file)
    (let ((stream (open (uiop:ensure-pathname file :namestring :native :ensure-directories-exist t)
                        :direction :output :if-exists :append :if-does-not-exist :create
                        :external-format :utf-8)))
      (setf *server-log* stream
            *error-output* stream
            *trace-output* stream)
      stream)))

(defun http-token (opts)
  "#118: the bearer token HTTP mode requires: the first line of --token-file,
else LISP_MCP_TOKEN; NIL with --no-token. Signals BAD-ARGUMENT when there is none."
  (cond ((getf opts :no-token) nil)
        ((stringp (getf opts :token-file))
         (let ((line (with-open-file (in (getf opts :token-file)) (read-line in nil ""))))
           (if (plusp (length (string-trim " " line)))
               (string-trim '(#\Space #\Tab #\Return) line)
               (error 'bad-argument :message (format nil "~A is empty" (getf opts :token-file))))))
        ((plusp (length (or (uiop:getenv "LISP_MCP_TOKEN") ""))) (uiop:getenv "LISP_MCP_TOKEN"))
        (t (error 'bad-argument
                  :message "--transport http needs a token: --token-file FILE (0600), LISP_MCP_TOKEN, or --no-token"))))

(defun cli-roots (opts)
  "#127: every --root of OPTS (a PARSE-CLI plist) in order, else MCP_PROJECT_ROOT,
else the current directory. The first is the default root."
  (or (loop for (key value) on opts by #'cddr
            when (eq key :root)
              collect (if (stringp value)
                          value
                          (error 'bad-argument :message "--root needs a directory")))
      (list (or (uiop:getenv "MCP_PROJECT_ROOT") (uiop:getcwd)))))

(defun http-endpoints (server root tools opts)
  "#118: the endpoints of HTTP mode, ((path . server) …): SERVER (all groups, or
--tools) at /mcp; without --tools also /code and /image, servers of the code
and image presets, as the two stdio servers were (a client mounts them under
the old names). Each endpoint has its own sessions and images."
  (cons (cons "/mcp" server)
        (unless tools
          (let ((tool-list (or (getf opts :tool-list) (uiop:getenv "LISP_MCP_TOOL_LIST") *server-tool-list*)))
            (prog1 (list (cons "/code" (make-lisp-mcp-server :root root :tools "code" :tool-list tool-list))
                         (cons "/image" (make-lisp-mcp-server :root root :tools "image" :tool-list tool-list)))
              ;; MAKE-LISP-MCP-SERVER set the globals to the last one made
              (setf *state* (server-state server) *server* server))))))

(defun main (&key (args (uiop:command-line-arguments)))
  "Entry point: lisp-mcp [--transport stdio|http] [--root DIR]… [--host H] [--port P]
[--spawn slynk|swank|python|node|shell|powershell] [--attach HOST:PORT] [--backend slynk|swank]
(--attach backend: default slynk, *DEFAULT-BACKEND*)
--root may repeat (#127): each DIR bounds a Lisp-Mcp-Root, the first is the
default root; with none, MCP_PROJECT_ROOT or the current directory.
[--max-output-lines N] [--max-output-chars N] (or LISP_MCP_MAX_OUTPUT_LINES / _CHARS)
[--verbose] (or LISP_MCP_VERBOSE=1): verbose output by default.
[--tools GROUPS] (or LISP_MCP_TOOLS): comma list of source, edit, output, repl,
debug, inspect, jobs, or the presets code (source,edit,output), image
(repl,debug,inspect,jobs,output) and all (the default).
[--tool-list live|all-until-connected|all] (or LISP_MCP_TOOL_LIST): which
tools tools/list shows (*TOOL-LIST-MODES*; default all, *SERVER-TOOL-LIST*).
[--log FILE]: the server's notes and stray stderr go to FILE (#117).
HTTP (#118, SERVE-HTTP): POST http://HOST:PORT/mcp (default 127.0.0.1:7391),
--token-file FILE (or LISP_MCP_TOKEN; --no-token for none), --orphan-timeout SECONDS."
  (process-protocol:reset-inherited-exception-ports) ; #27, before anything traps
  (open-server-log (getf (parse-cli args) :log))
  (let* ((opts (parse-cli args))
         (root (cli-roots opts))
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
              (port (parse-integer (getf opts :port "7391")))
              (token (http-token opts))
              (endpoints (http-endpoints server root tools opts)))
          (unless (find-package "MCP-BACKEND-STREAMABLE-HTTP")
            (let ((*standard-output* (server-log-stream)) (*error-output* (server-log-stream)))
              (asdf:load-system "lisp-mcp/http")))
          ;; serve-http returns once the listener runs: wait here, or the
          ;; process (a saved executable, the .ros script) ends with MAIN
          (setf *http-server* (funcall 'serve-http endpoints
                                       :host host :port port :token token
                                       :orphan-timeout (let ((s (getf opts :orphan-timeout)))
                                                         (and (stringp s) (parse-integer s)))))
          (let ((roots (mapcar #'namestring (state-roots (server-state server)))))
            (server-log "lisp-mcp ~A: listening on http://~A:~D/ (endpoints ~{~A~^ ~}; root~P ~{~A~^, ~}; token ~:[off~;on~])"
                        *version* host port (mapcar #'first endpoints)
                        (length roots) roots token))
          (wait-for-http-server *http-server*))
        (progn
          (mcp-backend-stdio:use-stdio-mcp-backend)
          ;; #90: each request on its own thread (mcp-backend-stdio 0.4.0), so a slow
          ;; repl call does not hold source-read; the tools read these specials there
          (mcp:mcp-serve server :bindings *serving-specials*)))))
