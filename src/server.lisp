(in-package #:lisp-mcp)

(defparameter *instruction-parts*
  '((:source "SOURCE (read only, never evaluates): source-outline, source-read (form + file hash), source-check (reader errors, imbalances with fix, lint), source-find-*.")
    (:source-image " live=true adds the image's answer.")
    (:edit "
EDIT (structural, never unbalanced; the only way to write .lisp): one edit call takes edits, a list of {op, …} run in order, each on the text the ones before left. All are verified before any write; one failure writes nothing and its error names the index. An item's path defaults to the call's. Ops: replace (locator, code), insert (locator, code, where: after|before|first|last), delete (locator), wrap (locator, head), splice | raise | transpose (locator), slurp | barf (locator, direction: forward), move (locator, target_locator, target_path, where), repair (index: 0), rename-symbol (symbol, new_name; an item path limits it to that file), add-export (package, symbol), new-file (path, code). Locator: a pattern \"(defun foo _ ___ (:target (let ___)))\": _ one form, __ one+, ___ any; mark (:target P), depth (:deep P), roles (:args) (:doc) (:decls) (:body); context (:in C P) (:near LINE P), pick (:nth N P). Results print patterns. Shorthand: \"defun foo\", \"f//let\", path:0.2, line:12[:col], offset:N, hash:H, comment:N[-M]. where first|last: inside the target. An item's expected_hash (source-read's hash or read's sha256:<64 hex>) is checked against the file before the call (a stale one shows the form and hash now); dry_run shows one diff per file. Code is re-indented.")
    (:edit-image " compile=true appends the image's notes.")
    (:repl "
LIVE (separate process): repl-spawn (SBCL with Slynk, or Swank if named; or backend python, node, shell, powershell) or repl-connect, then repl-eval / repl-compile / repl-load-system / repl-run-tests. Tools show once a connection can run them; repl-list shows what each connection can do.")
    (:debug "
DEBUG: an error returns the debugger state: debug-backtrace, debug-frame-locals, debug-eval-in-frame, debug-step, then debug-invoke-restart.")
    (:inspect "
INSPECT: inspect (code, result id) → iN; inspect-part {inspector: iN}.")
    (:ui "
UI: see ui-tree.")
    (:jobs "
JOBS: a call past its timeout (seconds) keeps running as job jN: do not start it again; job-wait for it; job-cancel interrupts it.")
    (:output "
LONG OUTPUT: a cut-short result names a stored id oN: read it with output-read (offset, grep), do not re-run."))
  "Server instruction text by group; :source-image and :edit-image are added
when an image group is on too. 0.25.0 (#148): the :ui part is this short
because the whole text has a budget of 2650 characters (tests/jobs-test.lisp),
17 of them free when the ui group came; what an agent needs to know about
`run` and paths is in the descriptions of ui-tree, ui-find and ui-act.")

(defparameter *argument-notes*
  '(((:source :edit :repl) "path is relative to the root")
    ((:source :edit :repl) "symbol may be pkg:name, package is for an unqualified one")
    ((:repl :debug :inspect) "context is package for any runtime (module, directory)")
    ((:repl :debug :inspect :ui :jobs) "connection names an image (default: the latest)")
    ((:edit :repl :debug :inspect) "verbose=true gives full detail"))
  "Arguments that carry no description, explained once: (groups text).")

(defun duration-text (seconds)
  "SECONDS in words: 90 seconds, 30 minutes, 1 hour."
  (loop for (unit . name) in '((86400 . "day") (3600 . "hour") (60 . "minute") (1 . "second"))
        when (and (>= seconds unit) (zerop (mod seconds unit)))
          return (format nil "~D ~A~:*~:*~P" (floor seconds unit) name)
        finally (return (format nil "~D seconds" seconds))))

(defun server-instructions (&key (state *state*) orphan-timeout save-idle)
  "Instructions for the groups STATE offers: their parts and their resources.
ORPHAN-TIMEOUT (#219) and SAVE-IDLE (#220): the seconds SERVE-HTTP was given,
told to a client that may spawn images."
  (let* ((groups (state-tool-groups state))
         (image (image-tools-p :state state))
         (keys (append groups
                       (and image (member :source groups) '(:source-image))
                       (and image (member :edit groups) '(:edit-image))))
         (resources (append (and (member :source groups) '("lisp-source:///{path}"))
                            (and image '("repl://{connection}/output and /debugger (subscribable)" "repl://connections"))
                            (and (member :jobs groups) '("lisp-job://{id}"))
                            (and (member :output groups) '("lisp-output://{id}")))))
    (string-trim '(#\Newline)
                 (with-output-to-string (s)
                   (loop for (key text) in *instruction-parts*
                         when (member key keys) do (write-string text s))
                   (when (and image save-idle)
                     (format s "~%IDLE IMAGES: an SBCL or CCL image that no call has used for ~A is written to disk; the next call on it starts it again with its definitions and variables, and says so. Threads, open files and sockets are gone then. One with a running job, threads of its own or an open debugger stays in memory."
                             (duration-text save-idle)))
                   (when (and image orphan-timeout)
                     (format s "~%IMAGES DO NOT LAST: ~A after the last call of a session that has ended, its images are stopped (one with a running job may finish it~:[~;; one on disk is kept ~A~]). Keep what matters in files, not only in the image."
                             (duration-text orphan-timeout) save-idle (duration-text *saved-image-seconds*)))
                   (let ((notes (loop for (on text) in *argument-notes*
                                      when (intersection on groups) collect text)))
                     (when notes
                       (format s "~%ARGS: ~{~A~^; ~}." notes)))
                   (when resources
                     (format s "~%Resources: ~{~A~^, ~}." resources))))))

(defun resource-text (thunk)
  "Run THUNK for a resource read; this server's errors become MCP errors."
  (handler-case (funcall thunk)
    (lisp-mcp-error (e)
      (error 'mcp:mcp-error :message (princ-to-string e) :code -32602))))

(defun complete-prefix (candidates value)
  (let ((matches (remove-if-not (lambda (c) (and (>= (length c) (length value))
                                                 (string= value c :end2 (length value))))
                                candidates)))
    (subseq matches 0 (min 100 (length matches)))))

(defun register-resources (server)
  "Resources of the groups this server offers (#159: the templates of
DEFINE-RESOURCE-TEMPLATE, by group)."
  (dolist (group *resource-template-groups*)
    (when (resource-group-on-p group)
      (loop for (nil template-group make) in *resource-templates*
            when (eq template-group group)
              do (mcp:register-resource-template server (funcall make)))
      (when (eq group :image)
        (register-image-resources server)))))

(define-resource-template "lisp-source:///{+path}"
    (:name "lisp-source" :group :source
     :description "Outline of a project file (definitions, lines, structural paths, file hash)."
     :complete (lambda (name value)
                 (declare (ignore name))
                 (complete-prefix (mapcar #'relative-name (project-files)) value)))
  (multiple-value-bind (parsed name) (read-project-file path)
    (render-outline parsed name)))

(define-resource-template "lisp-job://{id}"
    (:name "lisp-job" :group :jobs
     :description "A background job's state, and its result once it is done. Subscribe to be told when it ends.")
  ;; #117: a subscriber is told when the job ends
  (render-job (find-job id)))

(defun connection-names (name value)
  "Completion of a connection name."
  (declare (ignore name))
  (complete-prefix (mapcar #'car (connections-snapshot)) value))

(define-resource-template "repl://{connection}/output"
    (:name "repl-output" :group :image
     :description "Output an image wrote outside eval results. Subscribe to be told when it grows."
     :complete #'connection-names)
  (repl:repl-output (find-connection connection)))

(define-resource-template "repl://{connection}/debugger"
    (:name "repl-debugger" :group :image
     :description "The innermost debugger level of an image, or a note that it is not in the debugger. Subscribe to be told when it changes."
     :complete #'connection-names)
  (let ((state (repl:repl-debugger-state (find-connection connection))))
    (if state (render-debugger state) (format nil "Not in the debugger~%"))))

(defun register-image-resources (server)
  "The image group's plain resources (its templates: DEFINE-RESOURCE-TEMPLATE)."
  (mcp:register-resource
   server
   (mcp:make-mcp-resource
    "repl://connections" :name "repl-connections" :mime-type "text/plain"
    :description "Live image connections."
    :handler (lambda (resource)
               (declare (ignore resource))
               (call-tool-text "repl-list" (mcp:json-object))))))

(defun call-tool-text (name args)
  (funcall (tool-def-handler (find-tool name)) args))

(defun served-handler (tool &key (wrap #'identity) (inner #'identity))
  "TOOL's handler as a server calls it: a job when it has a job timeout,
its result bounded unless it is unbounded (#154: both from TOOL's slots).
WRAP takes the (job) handler and returns the one to bound. #93: INNER takes
TOOL's own handler and returns the one to run (inside the job). #220: the text
starts with what is to be said of images started again for the call."
  (let* ((name (tool-def-name tool))
         (handler (funcall inner (tool-def-handler tool))))
    (noting-handler
     (bounded-handler name (funcall wrap (if (tool-def-job-timeout tool) (job-handler name handler) handler))))))

(defun content-handler (handler)
  "HANDLER as mcp-protocol calls it (#151): its text, or a result whose content
is its text block followed by its second value, a list of content blocks."
  (lambda (args)
    (multiple-value-bind (text blocks) (funcall handler args)
      (if (and blocks (stringp text))
          (mcp:tool-result (cons (mcp:make-text-content text) blocks))
          text))))

(defparameter *image-arguments* '("live" "compile" "connection")
  "Arguments of source and edit tools that only matter with a live image.")

(defun tool-schema (tool-name schema)
  "SCHEMA as this server offers it: verbose and timeout where they apply,
without the image arguments of a source or edit tool when no image group is on."
  (let ((schema (add-job-argument tool-name (add-verbose-argument tool-name schema))))
    (if (and (member (tool-group tool-name) '(:source :edit)) (not (image-tools-p)))
        (schema-without schema *image-arguments*)
        schema)))

(defmacro build-version ()
  "The lisp-mcp system's version when this file is compiled, as a literal."
  (asdf:component-version (asdf:find-system "lisp-mcp")))

(defparameter *version* (build-version)
  "lisp-mcp's version, from lisp-mcp.asd at build time; initialize reports it.")

(defclass lisp-mcp-server (mcp:mcp-server)
  ((state :initarg :state :reader server-state
          :documentation "The LISP-MCP-STATE this server serves."))
  (:documentation "0.14.0 (#43): tools/list shows the tools VISIBLE-TOOL-NAMES gives; every
registered tool can still be called."))

(defmethod mcp:list-tools ((server lisp-mcp-server) &key cursor)
  (declare (ignore cursor))
  (let ((visible (visible-tool-names :state (server-state server))))
    (remove-if-not (lambda (tool) (member (mcp:mcp-tool-name tool) visible :test #'string=))
                   (call-next-method))))

(defmethod mcp:set-log-level :after ((server lisp-mcp-server) level &key)
  "#117: from now on the session gets log messages (image output, debugger
notices, job ends), filtered by LEVEL."
  (declare (ignore level))
  (note-logs-wanted :state (server-state server)))

(defmethod mcp:mcp-initialize :after ((server lisp-mcp-server) &key client-info &allow-other-keys)
  "0.25.0 (#148): the client's name (clientInfo.name) is the caller the ui
tools give ui-protocol for this session (UI-CALLER)."
  (let ((name (and (hash-table-p client-info) (gethash "name" client-info))))
    (when (and (stringp name) (plusp (length name)))
      (let ((*state* (server-state server)))
        (setf (space-client-name (current-space)) name)))))

(defmethod mcp:subscribe-resource :around ((server lisp-mcp-server) uri &key)
  "0.25.0 (#148): a subscription to lisp-ui://{run}/tree starts this session's
watcher of the run (PREPARE-UI-WATCH). It ends by itself once the
subscription, the session or the connection is gone."
  (let ((start (let ((*state* (server-state server)))
                 (prepare-ui-watch uri :server server))))
    (multiple-value-prog1 (call-next-method)
      (when start (funcall start)))))

(defmethod mcp:listen-subscriptions :around ((server lisp-mcp-server) filters &key)
  "0.25.0 (#148): subscriptions/listen (2026-07-28 era) with lisp-ui://{run}/tree
among its resourceSubscriptions starts the same watcher of each such run as
resources/subscribe does, once the listen is recorded. A run that cannot be
watched refuses the listen, as it refuses a subscription."
  (let* ((uris (and (hash-table-p filters) (gethash "resourceSubscriptions" filters)))
         (starts (let ((*state* (server-state server)))
                   (loop for uri in (and (typep uris 'sequence) (coerce uris 'list))
                         for start = (and (stringp uri) (prepare-ui-watch uri :server server))
                         when start collect start))))
    (multiple-value-prog1 (call-next-method)
      (mapc #'funcall starts))))

(defun make-lisp-mcp-server (&key (root (uiop:getcwd)) read-roots (name "lisp-mcp") (version *version*) tools tool-list
                               index-cache)
  "MCP server rooted at ROOT with the tools and resources of the groups TOOLS
selects (see PARSE-TOOL-GROUPS; default all). ROOT is a directory, or a list
of directories (#127): the first is the default root, and a Lisp-Mcp-Root
header (SERVE-HTTP) must name a directory inside one of them. READ-ROOTS
(#172), a list of directories (default none): source-outline, source-read and
source-check take an absolute path inside one; edit refuses it; source-find-*
and source-packages do not scan them. TOOL-LIST (0.14.0) says which of them
tools/list shows (see *TOOL-LIST-MODES*; default *TOOL-LIST*, :LIVE).
INDEX-CACHE (#93; a directory, default NIL: off) keeps each root's code
index in a file there, written before a tool that changed it returns and read
when the index is first made. Binds *STATE* and *SERVER*."
  (setf *state* (make-state :root root :read-roots read-roots :tool-groups tools :tool-list tool-list :index-cache index-cache))
  (process-backend-uiop:use-uiop-process-backend)
  (let* ((state *state*)
         (server (make-instance 'lisp-mcp-server :name name :version version :state state))
         (inner (if (state-index-cache state)
                    (lambda (handler) (index-saving-handler state handler))
                    #'identity)))
    (setf (mcp:mcp-server-instructions server) (server-instructions)
          (state-server state) server
          *server* server)
    (dolist (tool (tool-catalog))
      (let ((tool-name (tool-def-name tool)))
        (when (group-on-p (tool-def-group tool))
          (mcp:register-tool server
                             (mcp:make-mcp-tool tool-name :description (tool-def-description tool)
                                                          :input-schema (tool-schema tool-name (tool-def-schema tool))
                                                          :annotations (tool-def-annotations tool)
                                                          :handler (content-handler
                                                                    (served-handler tool
                                                                                    :inner inner
                                                                                    :wrap (lambda (handler)
                                                                                            ;; 0.25.0 (#148): outside the job handler, in the request's thread
                                                                                            (ui-probing-handler tool-name handler)))))))))
    (register-resources server)
    server))
