(in-package #:lisp-mcp)

(defun cli-option (name kind help &rest keys)
  (apply #'stack-cli:make-option :name name :long name :kind kind :help help keys))

(defun cli-command ()
  "#157: lisp-mcp's command line, declared with cli-protocol: typed values,
environment fallbacks and --help."
  (stack-cli:make-command
   :name "lisp-mcp" :version *version*
   :description "Common Lisp MCP server: static analysis, structural editing, live images."
   :options
   (list (cli-option "transport" :choice "stdio, or http: POST http://HOST:PORT/mcp (#118)"
                                 :choices '("stdio" "http") :default "stdio")
         (cli-option "root" :list "A directory the tools may use; repeat for more, the first is the default (#127). None: $MCP_PROJECT_ROOT, else the current directory")
         (cli-option "read-root" :list "A directory source-outline, source-read and source-check may read by absolute path; edit refuses it, source-find-* do not scan it; repeat for more (#172)")
         (cli-option "skip" :list "A directory name, or an absolute path, that scans of the root leave out, besides node_modules; its files can still be read and edited; repeat for more (#213)")
         (cli-option "tools" :string "Tool groups, comma list: source, edit, output, repl, debug, inspect, jobs, ui, or the presets code, image, all (the default)"
                             :env "LISP_MCP_TOOLS")
         (cli-option "tool-list" :choice "Which tools tools/list shows (default all)"
                                 :choices (mapcar #'string-downcase *tool-list-modes*) :env "LISP_MCP_TOOL_LIST")
         (cli-option "max-output-lines" :integer "Cut tool results past N lines" :env "LISP_MCP_MAX_OUTPUT_LINES")
         (cli-option "max-output-chars" :integer "Cut tool results past N characters" :env "LISP_MCP_MAX_OUTPUT_CHARS")
         (cli-option "verbose" :flag "Verbose results by default (or LISP_MCP_VERBOSE=1)")
         (cli-option "spawn" :choice "Start a session at startup"
                             :choices '("slynk" "swank" "python" "node" "shell" "powershell"))
         (cli-option "attach" :string "HOST:PORT of a running Slynk or Swank server to attach at startup")
         (cli-option "backend" :choice "Wire of --attach (default slynk)" :choices '("slynk" "swank"))
         (cli-option "log" :string "The server's notes and stray stderr go to FILE (#117)")
         (cli-option "index-cache" :string "Keep each root's code index in an SQLite database in DIR, so a restart does not read every file again (#93)"
                                   :env "LISP_MCP_INDEX_CACHE")
         (cli-option "host" :string "HTTP host" :default "127.0.0.1")
         (cli-option "port" :integer "HTTP port" :default 7391)
         (cli-option "token-file" :string "HTTP bearer token: the first line of FILE (else $LISP_MCP_TOKEN)")
         (cli-option "no-token" :flag "HTTP without a token")
         (cli-option "orphan-timeout" :integer "HTTP: seconds before an idle session's images are dropped")
         (cli-option "save-idle" :integer "HTTP: seconds without a call after which an SBCL or CCL image is written to disk; the next call on it starts it again (#220)")
         (cli-option "image-dir" :string "HTTP: where --save-idle keeps images (default: a directory in the temporary one)"))))

(defun parse-command-line (args)
  "#157: ARGS (argv strings) → a plist of typed option values by keyword, with
:HELP T for --help. Signals STACK-CLI:CLI-PARSE-ERROR for an unknown option or
a bad value, STACK-CLI:CLI-USAGE-ERROR for a stray argument."
  (multiple-value-bind (opts free) (stack-cli:parse (cli-command) args)
    (when free
      (error 'stack-cli:cli-usage-error :message (format nil "Unexpected argument ~A" (first free))))
    opts))

(defvar *http-server* nil
  "The http-server-protocol server MAIN started for --transport http, while it runs.")

(defun wait-for-http-server (server &key (poll 0.5))
  "Block while SERVER runs; stop it when the wait ends, also on an interrupt
(C-c, SIGINT) or a process exit (SIGTERM). The log says which (#192). → NIL"
  (let ((reason "the process was told to exit"))
    (unwind-protect
         (handler-case
             (progn (loop while (uiop:symbol-call "HTTP-SERVER-PROTOCOL" "RUNNING-P" server)
                          do (sleep poll))
               (setf reason "the HTTP listener stopped"))
           ;; #116: Ctrl-C on every Lisp process-protocol supports
           (process-protocol:user-interrupt () (setf reason "interrupted")))
      (server-log "server ended: ~A" reason)
      (uiop:symbol-call "HTTP-SERVER-PROTOCOL" "STOP" server)
      (setf *http-server* nil)))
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

(defun log-unhandled-conditions ()
  "#192: a condition no handler takes, in any thread, is logged with its time
before the debugger hook that was there runs (in the saved executable: the
backtrace, then exit). Running out of heap inside a GC is no condition: the
runtime writes that to the process's stderr, which the launcher keeps."
  #+sbcl
  (let ((next sb-ext:*invoke-debugger-hook*))
    (setf sb-ext:*invoke-debugger-hook*
          (lambda (condition hook)
            (server-log "unhandled ~A in thread ~A: ~A" (type-of condition)
                        (bt2:thread-name (bt2:current-thread)) condition)
            (when next (funcall next condition hook)))))
  nil)

(defun http-token (opts)
  "#118: the bearer token HTTP mode requires: the first line of --token-file,
else LISP_MCP_TOKEN (an environment variable only: no secret on the command
line); NIL with --no-token. Signals BAD-ARGUMENT when there is none."
  (let ((file (getf opts :token-file)))
    (cond ((getf opts :no-token) nil)
          (file
           (let ((line (with-open-file (in file) (read-line in nil ""))))
             (if (plusp (length (string-trim " " line)))
                 (string-trim '(#\Space #\Tab #\Return) line)
                 (bad-argument "~A is empty" file))))
          ((plusp (length (or (uiop:getenv "LISP_MCP_TOKEN") ""))) (uiop:getenv "LISP_MCP_TOKEN"))
          (t (bad-argument "--transport http needs a token: --token-file FILE (0600), LISP_MCP_TOKEN, or --no-token")))))

(defun cli-roots (opts)
  "#127: every --root of OPTS (a PARSE-COMMAND-LINE plist) in order, else
MCP_PROJECT_ROOT, else the current directory. The first is the default root."
  (or (getf opts :root)
      (list (or (uiop:getenv "MCP_PROJECT_ROOT") (uiop:getcwd)))))

(defun http-endpoints (server root tools opts)
  "#118: the endpoints of HTTP mode, ((path . server) …): SERVER (all groups, or
--tools) at /mcp; without --tools also /code and /image, servers of the code
and image presets, as the two stdio servers were (a client mounts them under
the old names). Each endpoint has its own sessions and images."
  (cons (cons "/mcp" server)
        (unless tools
          (let ((tool-list (or (getf opts :tool-list) *server-tool-list*)))
            (prog1 (list (cons "/code" (make-lisp-mcp-server :root root :read-roots (getf opts :read-root) :tools "code" :tool-list tool-list
                                                             :index-cache (getf opts :index-cache)))
                         (cons "/image" (make-lisp-mcp-server :root root :read-roots (getf opts :read-root) :tools "image" :tool-list tool-list)))
              ;; MAKE-LISP-MCP-SERVER set the globals to the last one made
              (setf *state* (server-state server) *server* server))))))

(defun main (&key (args (uiop:command-line-arguments)))
  "Entry point: lisp-mcp [options]; lisp-mcp --help lists them (CLI-COMMAND,
#157). A bad command line prints the error and exits 2."
  (process-protocol:reset-inherited-exception-ports) ; #27, before anything traps
  (let ((opts (handler-case (parse-command-line args)
                (stack-cli:cli-error (e)
                  (format *error-output* "~&lisp-mcp: ~A~%Try lisp-mcp --help.~%" e)
                  (finish-output *error-output*)
                  (uiop:quit 2)))))
    (cond ((getf opts :help)
           (stack-cli:format-usage (cli-command))
           (finish-output)
           (return-from main nil))
          ((getf opts :version)
           (format t "lisp-mcp ~A~%" *version*)
           (finish-output)
           (return-from main nil)))
    (let ((features (source-features)))
      (unless (eq features *features*) (setf src:*source-features* features)))
    (open-server-log (getf opts :log))
    (when (getf opts :log) (log-unhandled-conditions))
    (setf *skipped-directories* (append (getf opts :skip) *skipped-directories*))
    (let* ((root (cli-roots opts))
           (tools (let ((spec (getf opts :tools)))
                    (and spec (plusp (length (string-trim " " spec))) spec)))
           (server (make-lisp-mcp-server :root root :read-roots (getf opts :read-root) :tools tools
                                         :tool-list (or (getf opts :tool-list) *server-tool-list*)
                                         :index-cache (getf opts :index-cache))))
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
      (if (string= (getf opts :transport) "http")
          (let ((host (getf opts :host))
                (port (getf opts :port))
                (token (http-token opts))
                (endpoints (http-endpoints server root tools opts)))
            (unless (find-package "MCP-BACKEND-STREAMABLE-HTTP")
              (let ((*standard-output* (server-log-stream)) (*error-output* (server-log-stream)))
                (asdf:load-system "lisp-mcp/http")))
            ;; serve-http returns once the listener runs: wait here, or the
            ;; process (a saved executable, the .ros script) ends with MAIN
            (setf *http-server*
                  (handler-case (funcall 'serve-http endpoints
                                         :host host :port port :token token
                                         :orphan-timeout (getf opts :orphan-timeout)
                                         :save-idle (getf opts :save-idle)
                                         :image-directory (index-cache-directory (getf opts :image-dir)))
                    (cannot-listen (e)              ; #192: one line, no backtrace
                      (if *server-log*
                          (server-log "~A" e)
                          (format *error-output* "~&lisp-mcp: ~A~%" e))
                      (finish-output *error-output*)
                      (uiop:quit 3))))
            (let ((roots (mapcar #'namestring (state-roots (server-state server)))))
              (server-log "lisp-mcp ~A: listening on http://~A:~D/ (endpoints ~{~A~^ ~}; root~P ~{~A~^, ~}; token ~:[off~;on~])"
                          *version* host port (mapcar #'first endpoints)
                          (length roots) roots token))
            (wait-for-http-server *http-server*))
          (progn
            (mcp-backend-stdio:use-stdio-mcp-backend)
            ;; #207: a stdio client's console gets nothing; the log goes to --log or nowhere
            (unless *server-log*
              (log-protocol:configure :stream (make-broadcast-stream)))
            ;; #90: each request on its own thread (mcp-backend-stdio 0.4.0), so a slow
            ;; repl call does not hold source-read; the tools read these specials there
            (mcp:mcp-serve server :bindings *serving-specials*))))))
