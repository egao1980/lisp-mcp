(in-package #:lisp-mcp)

;;; Live image tools: the image is a separate process reached over Swank or
;;; Slynk, so evaluation never runs inside this server.

(defparameter +connection+ '("connection" "string" nil))
(defparameter +code+ '("code" "string" nil :required t))

(defparameter *backends*
  '(("swank" "repl-backend-swank" "MAKE-SWANK-BACKEND" :image)
    ("slynk" "repl-backend-slynk" "MAKE-SLYNK-BACKEND" :image)
    ;; floors: read tools must not run code (python 0.1.2, cdp 0.1.1), and
    ;; repl-protocol 0.11's per-connection turn (#104): python, shell and
    ;; powershell run concurrent calls, cdp takes them one at a time
    ("python" "repl-backend-python" "MAKE-PYTHON-BACKEND" :command "0.4.0")
    ("node" "repl-backend-cdp" "MAKE-CDP-BACKEND" :command "0.2.2")
    ("page" "repl-backend-cdp" "MAKE-CDP-BACKEND" nil "0.2.2")
    ("shell" "repl-backend-shell" "MAKE-SHELL-BACKEND" :program "0.4.0")
    ("powershell" "repl-backend-powershell" "MAKE-POWERSHELL-BACKEND" :command "0.3.0"))
  "The `backend` values: (name system constructor spawn [floor]). The system's
package has its name. SPAWN says how repl-spawn starts one: :IMAGE (a Lisp
image, SPAWN-IMAGE-FOR-ROOT), :COMMAND / :PROGRAM (the constructor's key for
the interpreter), NIL (attach only). FLOOR is the oldest version of the system
this server drives. swank and slynk come with lisp-mcp; the others are optional
systems, loaded when first asked for (ENSURE-BACKEND-SYSTEM).")

(defparameter *default-backend* "slynk"
  "The `backend` of repl-spawn and repl-connect when a call names none (#112).
Slynk: a Swank image puts :SWANK on *FEATURES*, and libraries with #+swank
code compile it into fasls a plain build then shares. Swank loads only when a
call names it.")

(defvar *backend-load-lock* (bt2:make-lock :name "lisp-mcp backend load"))

(defun ensure-backend-system (backend system &optional floor)
  "The package of SYSTEM, the repl-protocol backend behind the `backend` value
BACKEND; the system is loaded first when its package is not there. Signals
BACKEND-MISSING when ASDF does not find it, or a system it depends on, or when
it is older than FLOOR (a version string)."
  (flet ((backend-package () (find-package (string-upcase system)))
         (check-floor ()
           (let ((found (asdf:find-system system nil)))
             (when (and floor found (not (asdf:version-satisfies found floor)))
               (error 'backend-missing :runtime backend :system system :floor floor
                                       :found (asdf:component-version found))))))
    (check-floor)
    (or (backend-package)
        (bt2:with-lock-held (*backend-load-lock*)
          (or (backend-package)
              (progn
                (unless (asdf:find-system system nil)
                  (error 'backend-missing :runtime backend :system system))
                (handler-case
                    ;; stdout may be the JSON-RPC channel
                    (let ((*standard-output* (server-log-stream))
                          (*error-output* (server-log-stream)))
                      ;; #117: stdout may be the JSON-RPC channel and a client prints a stdio
                      ;; server's stderr: load output goes to the server log
                      (server-log "loading ~A for backend ~A" system backend)
                      (asdf:load-system system :verbose nil))
                  (asdf:missing-component (e)
                    (error 'backend-missing :runtime backend :system system
                                            :missing (princ-to-string
                                                      (asdf/find-component:missing-requires e)))))
                (or (backend-package)
                    (error 'backend-missing :runtime backend :system system))))))))

(defun backend-entry (name)
  "The *BACKENDS* entry of the `backend` value NAME (default *DEFAULT-BACKEND*)."
  (or (assoc (or name *default-backend*) *backends* :test #'string-equal)
      (bad-argument "Unknown backend ~A (~{~A~^, ~})" name (mapcar #'first *backends*))))

(defun backend-named (name &rest initargs)
  "A repl-protocol backend for the `backend` value NAME (default
*DEFAULT-BACKEND*), made with INITARGS. Signals BACKEND-MISSING when its system
is not installed or is older than the entry's floor."
  (destructuring-bind (backend system constructor spawn &optional floor) (backend-entry name)
    (declare (ignore spawn))
    (apply (uiop:find-symbol* constructor (ensure-backend-system backend system floor)) initargs)))

(defun conn (args) (find-connection (arg-string args "connection")))

(defun timeout (args) (or (arg-int args "timeout") repl:*repl-timeout*))

(defun context-keys (args)
  "(:context X) for the `context` argument, or `package` (its name for a Lisp
image), else (): the protocol's per-call :CONTEXT (a package, a module, an
execution context, a directory)."
  (let ((context (or (arg-string args "context") (arg-string args "package"))))
    (and context (list :context context))))

(defun connection-argument-name (args)
  "The name of the connection ARGS address: the `connection` argument or the default."
  (or (arg-string args "connection") (state-default-connection *state*)))

(defun with-trace (args text)
  "TEXT, then the trace entries (:trace events) the connection of ARGS sent
since its last result."
  (let ((entries (take-trace (connection-argument-name args))))
    (if entries
        (format nil "~A~&Trace:~%~{  ~A~%~}" text entries)
        text)))

(defun process-stopped-p (process)
  "0.7.5 (#37): true when PROCESS (a process-protocol handle, or NIL for an
attached image) is stopped: `ps` reports state T (a job-control stop or
SIGSTOP). A stopped image answers nothing, so asking it would only wait.
Never signals; NIL on Windows or when ps cannot tell."
  (and process (not (uiop:os-windows-p))
       (ignore-errors
         (let ((pid (process-protocol:pid process)))
           (and pid
                (multiple-value-bind (code out)
                    (process-protocol:run (list "ps" "-o" "stat=" "-p" (princ-to-string pid))
                                          :output :string :timeout 5)
                  (let ((stat (string-left-trim '(#\Space #\Tab) (or out ""))))
                    (and (eql code 0) (plusp (length stat)) (char= #\T (char stat 0))))))))))

(defun stopped-image-note (process)
  "The line repl-list / job-status show for a stopped image PROCESS."
  (format nil "STOPPED: pid ~A is in state T (a job-control stop): it answers nothing and its jobs cannot finish. repl-disconnect (kill=true) stops it; or send SIGCONT.~%"
          (ignore-errors (process-protocol:pid process))))

(defun render-connection (name c)
  "Two lines for connection NAME: language, implementation, version, pid and
context; then its capabilities (what the image tools can do on it)."
  (let ((process (repl:connection-process c)))
    (if (process-stopped-p process)
        ;; #37: connection-info is a call into the image: do not wait on it
        (format nil "~A: ~A" name (stopped-image-note process))
        (let* ((info (repl:repl-connection-info c))
               (language (or (repl:connection-info-language info) :unknown)))
          (note-connection-language name language)
          (format nil "~A: ~(~A~) ~A ~A, pid ~A, context ~A~:[ (attached)~; (spawned)~]~%  capabilities: ~(~{~A~^ ~}~)~%"
                  name language
                  (repl:connection-info-implementation info) (repl:connection-info-version info)
                  (repl:connection-info-pid info) (repl:connection-info-context info)
                  process (repl:repl-capabilities c))))))

;;; Lifecycle

(defparameter *project-spawn-timeout* 600
  "Seconds a spawn under `cl-repo run` may take: it syncs the project first.")

(defun spawn-image-for-root (backend root &optional command)
  "REPL:REPL-SPAWN BACKEND in ROOT. Without COMMAND, a cl-repo project root
(an .asd at its top, cl-repo on PATH) runs the default image under `cl-repo
run --` (REPL:PROJECT-IMAGE-COMMAND), so the image finds the project and the
systems cl-repo installed for it: repl-load-system of the project would
otherwise enter the debugger with MISSING-COMPONENT. COMMAND is used as given."
  (let* ((default (repl:project-image-command root))
         (project (not (eq default repl:*default-image-command*))))
    (if (or command (not project))
        (repl:repl-spawn backend :command (or command repl:*default-image-command*) :directory root)
        (repl:repl-spawn backend :command default :directory root :timeout *project-spawn-timeout*))))

(defun spawn-directory (directory)
  "The directory repl-spawn starts in: the root, or DIRECTORY (relative to
the root, or absolute inside it; #71). It must exist and stay under the root,
symlinks resolved (RESOLVE-PROJECT-PATH)."
  (if (or (null directory) (member directory '("" "." "./") :test #'string=))
      (state-root *state*)
      (let* ((name (if (find (char directory (1- (length directory))) "/\\")
                       directory
                       (concatenate 'string directory "/")))
             (path (resolve-project-path name :must-exist nil)))
        (or (uiop:directory-exists-p path)
            (bad-argument "No such directory under the root: ~A" directory)))))

(defun spawn-command (string directory)
  "The argv list of the repl-spawn `command` STRING: cl-stack-pathlib's
RESOLVE-COMMAND-LINE, process-protocol's grammar for the platform plus the
CreateProcess search for an unquoted program path with spaces, relative to
DIRECTORY (lisp-mcp#129)."
  (fs:resolve-command-line string :directory directory))

(defun spawn-session (args)
  "REPL:REPL-SPAWN the session the repl-spawn arguments ARGS ask for, in the
root or its `directory` (SPAWN-DIRECTORY): a Lisp image (SPAWN-IMAGE-FOR-ROOT;
in a cl-repo project directory under `cl-repo run` there), or another
runtime's interpreter (`command`: program and leading arguments; for a shell
`program`)."
  (let* ((name (arg-string args "backend" *default-backend*))
         (root (spawn-directory (arg-string args "directory")))
         (command (let ((c (arg-string args "command")))
                    (and c (spawn-command c root))))
         (program (arg-string args "program")))
    (ecase (fourth (backend-entry name))
      (:image (spawn-image-for-root (backend-named name) root command))
      (:command (repl:repl-spawn (if command (backend-named name :command command) (backend-named name))
                                 :directory root))
      (:program (repl:repl-spawn (if program (backend-named name :program program) (backend-named name))
                                 :directory root))
      ((nil) (bad-argument "Backend ~A is attach only: use repl-connect with url" name)))))

(define-tool "repl-spawn"
    (args :description "Start a fresh session and connect: an SBCL image (Swank or Slynk), Python, Node.js, a shell or PowerShell."
          :kind :write :group :repl)
    (input-schema '("backend" "string" "Default slynk; swank only when named" :enum ("swank" "slynk" "python" "node" "shell" "powershell"))
                  '("name" "string" nil)
                  '("command" "string" "Command prefix (default: ros +Q run --; in a cl-repo project under cl-repo run --); python, node, powershell: the interpreter")
                  '("program" "string" "shell: bash (default), zsh, sh, a path")
                  '("directory" "string" "Subdirectory of the root to start in"))
  (let ((c (spawn-session args))
        (backend (arg-string args "backend" *default-backend*)))
    (multiple-value-bind (c name)
        (add-connection (arg-string args "name") c :prefix backend
                                                   :origin (and (eq (fourth (backend-entry backend)) :image)
                                                                (cons backend (spawn-directory (arg-string args "directory")))))
      (render-connection name c))))

(define-tool "repl-connect"
    (args :description "Attach to a running Swank or Slynk server (port), python or powershell helper (port, token), node or page (url)."
          :kind :write :group :repl)
    (input-schema '("port" "integer" nil)
                  '("host" "string" "Default 127.0.0.1")
                  '("backend" "string" "Default slynk" :enum ("swank" "slynk" "python" "powershell" "node" "page"))
                  '("token" "string" "The helper's token")
                  '("url" "string" "The inspector's ws:// URL")
                  '("name" "string" nil)
                  '("adopt" "string" "Take over another session's NAME (or LABEL/NAME)"))
  (if (arg-string args "adopt")
      ;; #118: an image another (often ended) session started
      (let* ((spec (arg-string args "adopt"))
             (slash (position #\/ spec))
             (adopt (if slash (subseq spec (1+ slash)) spec)))
        (multiple-value-bind (c name label)
            (adopt-connection adopt :from (and slash (subseq spec 0 slash)) :new-name (arg-string args "name"))
          (format nil "Adopted ~A from session ~A~@[ as ~A~]~%~A"
                  adopt label (and (string/= name adopt) name)
                  (render-connection name (if (saved-entry name) (find-connection name) c)))))
      (let* ((backend-name (arg-string args "backend" *default-backend*))
             (port (arg-int args "port"))
             (token (arg-string args "token"))
             (url (arg-string args "url"))
             (keys (append (and port (list :host (arg-string args "host" "127.0.0.1") :port port))
                           (and token (list :token token))
                           (and url (list :url url)))))
        (unless (or port url)
          (bad-argument "Give port (swank, slynk, python, powershell), url (node, page) or adopt (another session's connection)"))
        (let ((c (handler-case (apply #'repl:repl-connect (backend-named backend-name) keys)
                   ;; no session exists yet, so there is no capability list to show
                   (repl:repl-not-supported ()
                     (bad-argument "Backend ~A has no attach form: use repl-spawn" backend-name)))))
          (multiple-value-bind (c name) (add-connection (arg-string args "name") c :prefix "attached")
            (render-connection name c))))))

(defun idle-text (seconds)
  "SECONDS as 12 s, 5 min or 3 h."
  (cond ((< seconds 120) (format nil "~D s" seconds))
        ((< seconds 7200) (format nil "~D min" (round seconds 60)))
        (t (format nil "~D h" (round seconds 3600)))))

(define-tool "repl-list" (args :description "Live connections: language, version, context, capabilities; the default one is marked *. tool: why it is hidden." :group :repl)
    (input-schema '("tool" "string" nil))
  (alexandria:if-let ((tool (arg-string args "tool")))
    ;; 0.14.0 (#43): the visibility program's proof, in words
    (tool-visibility-text tool)
    (with-text (s)
      ;; #90: a snapshot, so the images are asked outside the state lock
      (multiple-value-bind (connections default) (connections-snapshot)
        (if (null connections)
            (format s "No connections. Use repl-spawn or repl-connect.~%")
            (loop for (name . c) in connections
                  do (format s "~:[ ~;*~]~A" (equal name default)
                             (alexandria:if-let ((dead (connection-dead-reason name)))
                               ;; #66: the image ended it; kept until repl-disconnect
                               (format nil "~A: DEAD: ~A. Its tools are hidden; repl-disconnect removes it.~%" name dead)
                               (cond ((saved-text name))
                                     ((and c (repl:repl-connected-p c)) (render-connection name c))
                                     (t (format nil "~A: closed~%" name))))))))
      ;; #118: other sessions' images: listed, not addressed by name
      (alexandria:when-let ((others (other-session-images)))
        (format s "Other sessions (repl-connect adopt=NAME takes one over):~%")
        (loop for (name label live idle) in others
              do (format s "  ~A  session ~A, ~:[ended~;live~], idle ~A~%" name label live (idle-text idle))))
      (alexandria:when-let ((hidden (hidden-tool-names)))
        (format s "Hidden until a connection can run them: ~{~A~^, ~}.~%" hidden)))))

(defvar *image-exit-timeout* 10
  "Seconds a kill (repl-disconnect kill=true, CLOSE-LISP-TOOLS) waits for a
spawned image to exit before it returns anyway.")

(defun disconnect-connection (conn &key kill)
  "REPL-DISCONNECT CONN. With KILL, a spawned image is killed and waited for
(at most *IMAGE-EXIT-TIMEOUT* seconds), so on return its working directory
can be removed (Windows keeps it in use while the process lives, #18). An
attached image keeps running. → CONN"
  (repl:repl-disconnect conn :kill kill)
  (let ((process (and kill (repl:connection-process conn))))
    (when process
      (handler-case (process-protocol:wait process :timeout *image-exit-timeout*)
        ;; Still alive after the timeout, or the handle cannot wait: the
        ;; kill was sent; do not hang the caller.
        (process-protocol:process-error () nil))))
  conn)

(defun connection-pid (conn)
  "The pid connection-info gives for CONN, or NIL when the image cannot say."
  (handler-case (repl:connection-info-pid (repl:repl-connection-info conn))
    (repl:repl-error () nil)))

(define-tool "repl-disconnect"
    (args :description "Close a connection; kill=true also stops a spawned image." :kind :write :group :repl)
    (input-schema +connection+ '("kill" "boolean" "Default true"))
  (let* ((name (or (arg-string args "connection") (state-default-connection *state*)))
         (saved (and name (saved-entry name))))
    (if (and saved (discard-saved-entry saved *state*))
        (format nil "Disconnected ~A~%It was idle and on disk; the saved image is deleted.~%" name)
        (let* ((c (find-connection name))
               (kill (arg-bool args "kill" t))
               ;; #168: an attached image (repl-connect) has no process here, so a kill
               ;; stops nothing; say so, with the pid to stop it by
               (attached (and kill (null (repl:connection-process c))))
               (pid (and attached (connection-pid c))))
          (disconnect-connection c :kill kill)
          (remove-connection name)
          (format nil "Disconnected ~A~%~:[~;It was attached (repl-connect), not spawned: nothing was killed, the image keeps running (pid ~A).~%~]"
                  name attached (or pid "unknown"))))))

;;; Evaluation

(define-tool "repl-eval"
    (args :description "Evaluate code in the session: values and output, or the debugger state."
          :kind :write :needs (repl:repl-eval) :group :repl :job-timeout 60 :verbose t)
    (input-schema +code+ +package+ +context+ +connection+
                  '("channel" "string" "Slynk channel (repl-channel-open)")
                  '("thread" "integer" "Image thread id, e.g. a debugger's: eval inside it"))
  (let ((channel (arg-string args "channel"))
        (thread (arg-int args "thread")))
    (if channel
        (render-eval (repl:repl-channel-eval (find-channel channel) (require-arg args "code")
                                             :timeout (timeout args)))
        (with-trace args
          ;; repl-protocol 0.8.0: :thread runs the request in that image thread
          (render-eval (apply #'repl:repl-eval (conn args) (require-arg args "code")
                              :timeout (timeout args)
                              (append (and thread (list :thread thread)) (context-keys args))))))))

(define-tool "repl-channel-open"
    (args :description "Open a Slynk REPL (own thread, package, #v history) for repl-eval's channel."
          :kind :write :needs (:channels) :group :repl)
    (input-schema +connection+ '("package" "string" nil) '("name" "string" nil))
  (let* ((c (conn args))
         ;; a connection without channels (Swank, other runtimes) refuses here:
         ;; CAPABILITY-HANDLER reports it (Swank itself would name its RPC)
         (channel (progn (repl:require-capability c :channels 'repl:repl-open-channel)
                    (apply #'repl:repl-open-channel c (context-keys args))))
         (name (add-channel (arg-string args "name") channel)))
    (format nil "Channel ~A open (package ~A)~%" name (repl:repl-channel-package channel))))

(define-tool "repl-channel-close" (args :description "Close a channel opened with repl-channel-open." :kind :write :needs (:channels) :group :repl)
    (input-schema '("channel" "string" nil :required t))
  (let* ((name (require-arg args "channel"))
         (channel (find-channel name)))
    (repl:repl-close-channel channel)
    (bt2:with-lock-held ((state-lock *state*))
      (remhash name (state-channels *state*)))
    (format nil "Closed ~A~%" name)))

(define-tool "repl-channel-list" (args :description "Open channels and their packages." :needs (:channels) :group :repl) (input-schema)
  (with-text (s)
    (let ((channels (channels-snapshot)))
      (if (null channels)
          (format s "No channels~%")
          (loop for (name . ch) in channels
                do (format s "~A: package ~A~:[~; (closed)~]~%" name (repl:repl-channel-package ch)
                           (repl:repl-channel-closed-p ch)))))))

(defparameter +fasl-elsewhere-form+
  "(let ((var (loop for p in '(\"SLYNK\" \"SWANK\")
                  thereis (and (find-package p) (find-symbol \"*FASL-PATHNAME-FUNCTION*\" p)))))
  (when (and var (null (symbol-value var)))
    (setf (symbol-value var)
          (lambda (file options)
            (declare (ignore options))
            (let* ((fasl (compile-file-pathname file))
                   (tmp (if (find-package \"UIOP\")
                            (funcall (find-symbol \"TEMPORARY-DIRECTORY\" \"UIOP\"))
                            #p\"/tmp/\"))
                   (dir (merge-pathnames (format nil \"lisp-mcp-fasl/~36R/\" (sxhash (directory-namestring file))) tmp)))
              (ensure-directories-exist dir)
              (merge-pathnames (make-pathname :name (pathname-name fasl) :type (pathname-type fasl)) dir)))))
  nil)"
  "#88: code for a Swank or Slynk image that sends the fasls of whole-file
compiles to a temporary directory instead of next to the source, unless the
image already set *FASL-PATHNAME-FUNCTION*.")

(defun send-fasls-elsewhere (connection)
  "#88: before a whole-file compile in a Swank/Slynk image, keep its fasl out
of the source tree."
  (when (typep connection 'repl:swank-family-connection)
    (repl:repl-eval connection +fasl-elsewhere-form+)))

(define-tool "repl-compile"
    (args :description "Compile a form (locator) or the whole file (then loaded); notes map to file positions."
          :kind :write :needs (repl:repl-compile-file) :group :repl :job-timeout 60 :verbose t)
    (input-schema +path+ '("locator" "string" "Form locator; omit for the whole file") +connection+)
  (let ((c (conn args))
        (locator (arg-string args "locator")))
    (if (lisp-connection-p c)
        (multiple-value-bind (parsed name) (read-project-file (require-arg args "path"))
          (if locator
              (let ((node (locate-in parsed locator)))
                (render-compile (compile-node c parsed node)
                                :label (format nil "~A ~A" name (path-string node))))
              (progn
                (progn (progress 0 1 "Compiling ~A" name)
                  (send-fasls-elsewhere c))
                (prog1 (render-compile (repl:repl-compile-file c (src:parsed-source-path parsed) :load t)
                                       :label name)
                  (progress 1 1 "Compiled ~A" name)))))
        ;; 0.8.0, another runtime: its file is not Lisp source to parse
        (let* ((file (resolve-project-path (require-arg args "path")))
               (name (relative-name file)))
          (when locator
            (bad-argument "A locator names a Lisp form; ~A is a ~(~A~) session: omit locator (the whole file is checked and loaded)"
                          (registered-name c) (connection-language c)))
          (progress 0 1 "Compiling ~A" name)
          (prog1 (render-compile (repl:repl-compile-file c file :load t) :label name)
            (progress 1 1 "Compiled ~A" name))))))

(define-tool "repl-load-system"
    (args :description "asdf:load-system in the image; other runtimes: import a module or load a script (name or path)."
          :kind :write :needs (repl:repl-load-system) :group :repl :job-timeout 300 :verbose t)
    (input-schema '("system" "string" nil :required t) +connection+)
  (let ((repl:*repl-timeout* (or (arg-int args "timeout") 300))
        (system (require-arg args "system")))
    (progress 0 1 "Loading ~A" system)
    (prog1 (with-trace args (render-eval (repl:repl-load-system (conn args) system) :quiet t))
      (progress 1 1 "Loaded ~A" system))))

(define-tool "repl-run-tests"
    (args :description "asdf:test-system in the image (Lisp only)." :kind :write :needs (repl:repl-eval) :lisp-only t :group :repl :job-timeout 600 :verbose t)
    (input-schema '("system" "string" nil :required t) +connection+)
  (let ((system (require-arg args "system"))
        (c (conn args)))
    (require-lisp-connection c "repl-run-tests" "runs asdf:test-system")
    (progress 0 1 "Testing ~A" system)
    (prog1 (render-eval (repl:repl-eval c
                                        ;; #94: strings in wire syntax (SBCL prints a base-string as #A(…))
                                        (format nil "(asdf:test-system ~A)" (repl:wire-form-string system))
                                        :timeout (or (arg-int args "timeout") 600))
                        :quiet t)
      (progress 1 1 "Tested ~A" system))))

(define-tool "repl-interrupt" (args :description "Interrupt the running evaluation (it enters the debugger)." :kind :write :needs (repl:repl-interrupt) :group :repl)
    (input-schema +connection+)
  (repl:repl-interrupt (conn args))
  (format nil "Interrupt sent; the pending repl-eval returns the debugger state (or an aborted result).~%"))

(define-tool "repl-output" (args :description "Image output outside eval results (other threads); clears it." :needs (repl:repl-output) :group :repl)
    (input-schema +connection+)
  (let ((text (repl:repl-output (conn args) :clear t)))
    (if (plusp (length text)) text (format nil "(no output)~%"))))

;;; Introspection

(define-tool "repl-describe" (args :description "DESCRIBE a symbol in the image." :needs (repl:repl-describe) :group :repl) (input-schema +symbol+ +package+ +context+ +connection+)
  (princ-to-string (apply #'repl:repl-describe (conn args) (require-arg args "symbol") (context-keys args))))

(define-tool "repl-documentation" (args :description "Documentation string of a symbol in the image." :needs (repl:repl-documentation) :group :repl) (input-schema +symbol+ +package+ +context+ +connection+)
  (or (apply #'repl:repl-documentation (conn args) (require-arg args "symbol") (context-keys args))
      "No documentation"))

(define-tool "repl-arglist" (args :description "Lambda list of a function or macro in the image." :needs (repl:repl-arglist) :group :repl) (input-schema +symbol+ +package+ +context+ +connection+)
  (or (apply #'repl:repl-arglist (conn args) (require-arg args "symbol") (context-keys args))
      "No arglist"))

(define-tool "repl-apropos" (args :description "Symbols matching a pattern in the image." :needs (repl:repl-apropos) :group :repl)
    (input-schema '("pattern" "string" nil :required t) +package+ +context+ '("external_only" "boolean" nil) +connection+)
  (format nil "~{~A~%~}" (apply #'repl:repl-apropos (conn args) (require-arg args "pattern")
                                :external-only (arg-bool args "external_only")
                                (context-keys args))))

(define-tool "repl-complete" (args :description "Symbol completions for a prefix in the image." :needs (repl:repl-completions) :group :repl)
    (input-schema '("prefix" "string" nil :required t) +package+ +context+ +connection+)
  (format nil "~{~A~%~}" (apply #'repl:repl-completions (conn args) (require-arg args "prefix") (context-keys args))))

(define-tool "repl-macroexpand" (args :description "Macroexpand a form in the image (all=true for full expansion)." :needs (repl:repl-macroexpand) :group :repl)
    (input-schema +code+ +package+ +context+ '("all" "boolean" nil) +connection+)
  (princ-to-string (apply #'repl:repl-macroexpand (conn args) (require-arg args "code")
                          :all (arg-bool args "all") (context-keys args))))

(define-tool "repl-xref" (args :description "Who calls, references, binds, sets, macroexpands or specializes a symbol (image)." :needs (repl:repl-xref) :group :repl)
    (input-schema '("type" "string" nil :required t :enum ("calls" "references" "binds" "sets" "macroexpands" "specializes"))
                  +symbol+ +package+ +context+ +connection+)
  (let ((type (find (require-arg args "type") '(:calls :references :binds :sets :macroexpands :specializes)
                    :key #'symbol-name :test #'string-equal)))
    (unless type (bad-argument "Unknown xref type"))
    (render-xrefs (apply #'repl:repl-xref (conn args) type (require-arg args "symbol") (context-keys args)))))

(define-tool "repl-find-definitions" (args :description "Source locations of a symbol's definitions, from the image." :needs (repl:repl-find-definitions) :group :repl)
    (input-schema +symbol+ +package+ +context+ +connection+)
  (render-xrefs (apply #'repl:repl-find-definitions (conn args) (require-arg args "symbol") (context-keys args))))

(define-tool "repl-threads" (args :description "Threads in the image." :needs (repl:repl-list-threads) :group :repl) (input-schema +connection+)
  (with-text (s)
    (dolist (th (repl:repl-list-threads (conn args)))
      (format s "~D: ~A [~A] ~A~%" (repl:thread-info-index th) (repl:thread-info-name th)
              (repl:thread-info-id th) (repl:thread-info-status th)))))

(define-tool "repl-trace"
    (args :description "Trace a function's calls (none named: all, where the runtime can); on=false stops. Entries come with later results."
          :kind :write :needs (repl:repl-trace) :group :repl)
    (input-schema '("function" "string" nil) '("on" "boolean" "Default true") +context+ +connection+)
  (let* ((c (conn args))
         (spec (or (arg-string args "function") :all))
         (on (arg-bool args "on" t))
         (result (apply (if on #'repl:repl-trace #'repl:repl-untrace) c spec (context-keys args))))
    (with-trace args
      (if (typep result 'repl:debugger-state)
          (render-debugger result)
          (format nil "~:[Trace off~;Tracing~]: ~A~%" on
                  (cond ((eq spec :all) "all")
                        ((and (listp result) result) (format nil "~{~A~^, ~}" result))
                        (t spec)))))))

;;; Debugger

(define-tool "debug-state" (args :description "The innermost debugger level, if any." :needs (:break-on-error) :group :debug :verbose t) (input-schema +connection+)
  (let ((state (repl:repl-debugger-state (conn args))))
    (if state (render-debugger state) (format nil "Not in the debugger~%"))))

(define-tool "debug-backtrace" (args :description "Backtrace frames of the innermost debugger level." :needs (repl:repl-backtrace) :group :debug :verbose t)
    (input-schema '("start" "integer" "Default 0") '("end" "integer" "Default 40") +connection+)
  (with-text (s)
    (dolist (f (repl:repl-backtrace (conn args) :start (arg-int args "start" 0) :end (arg-int args "end" 40)))
      (format s "~D: ~A~:[~; (restartable)~]~%" (repl:frame-info-index f) (repl:frame-info-description f)
              (repl:frame-info-restartable-p f)))))

(define-tool "debug-frame-locals" (args :description "Local variables of a frame." :needs (repl:repl-frame-locals) :group :debug :verbose t)
    (input-schema '("frame" "integer" nil :required t) +connection+)
  (let* ((c (conn args))
         (locals (repl:repl-frame-locals c (arg-int args "frame"))))
    (if locals
        (with-text (s)
          (loop for l in locals for i from 0
                do (format s "~D: ~A = ~A~%" i (repl:frame-local-name l) (repl:frame-local-value l))))
        (format nil "No locals~:[~; (compile with (debug 3) for more)~]~%" (lisp-connection-p c)))))

(define-tool "debug-frame-source" (args :description "Source location of a frame." :needs (repl:repl-frame-source) :group :debug :verbose t)
    (input-schema '("frame" "integer" nil :required t) +connection+)
  (render-location (repl:repl-frame-source (conn args) (arg-int args "frame"))))

(define-tool "debug-eval-in-frame" (args :description "Evaluate code in a frame's lexical environment." :kind :write :needs (repl:repl-eval-in-frame) :group :debug :verbose t)
    (input-schema '("frame" "integer" nil :required t) +code+ +package+ +context+ +connection+)
  (let ((v (apply #'repl:repl-eval-in-frame (conn args) (arg-int args "frame") (require-arg args "code")
                  (context-keys args))))
    (if (typep v 'repl:debugger-state)
        (render-debugger v)
        (format nil "=> ~A~%" v))))

(define-tool "debug-invoke-restart"
    (args :description "Invoke a restart by index; returns values, abort or a new debugger level."
          :kind :write :needs (repl:repl-invoke-restart) :group :debug :job-timeout 60 :verbose t)
    (input-schema '("restart" "integer" nil :required t) +connection+)
  (let* ((conn (conn args))
         (index (arg-int args "restart"))
         ;; the level REPL-INVOKE-RESTART acts on (the innermost), before it resumes
         (level (repl:repl-debugger-state conn)))
    (handler-case
        (let ((result (repl:repl-invoke-restart conn index)))
          (if (and level (null (repl:debugger-state-request-id level)))
              ;; no request waits on that level (H4b): its values go nowhere
              (let ((restart (find index (repl:debugger-state-restarts level)
                                   :key #'repl:restart-info-index)))
                (format nil "Invoked restart ~D [~A] in thread ~A; no tool call was waiting on that thread, so its values are not shown.~%"
                        index (if restart (repl:restart-info-name restart) "?")
                        (repl:debugger-state-thread level)))
              (with-trace args (render-eval result))))
      (repl:repl-invalid-restart (e)
        (bad-argument "~A" e)))))

(define-tool "debug-step"
    (args :description "Step from a frame: into, next or out (code with (debug 3), entered with step)."
          :kind :write :needs (repl:repl-step) :group :debug :job-timeout 60 :verbose t)
    (input-schema '("frame" "integer" "Default 0")
                  '("mode" "string" "Default into" :enum ("into" "next" "out")) +connection+)
  (with-trace args
    (render-eval (repl:repl-step (conn args) (arg-int args "frame" 0)
                                 :mode (let ((m (arg-string args "mode" "into")))
                                         (cond ((string-equal m "next") :next)
                                               ((string-equal m "out") :out)
                                               (t :into)))))))

(define-tool "inspect-history"
    (args :description "Inspect #v<entry>:<index> of a channel's history."
          :kind :write :needs (:channels :inspect) :group :inspect :verbose t)
    (input-schema '("channel" "string" nil :required t) '("entry" "integer" nil :required t)
                  '("index" "integer" "Default 0"))
  (let* ((channel (find-channel (require-arg args "channel")))
         (entry (arg-int args "entry"))
         (index (arg-int args "index" 0)))
    (render-opened (repl:repl-channel-connection channel)
                   (lambda () (repl:repl-channel-inspect channel entry index)))))

(define-tool "debug-return-from-frame" (args :description "Return a value (code) from a frame." :kind :write :needs (repl:repl-return-from-frame) :group :debug :verbose t)
    (input-schema '("frame" "integer" nil :required t) +code+ +connection+)
  (format nil "~A~%" (repl:repl-return-from-frame (conn args) (arg-int args "frame") (require-arg args "code"))))

(define-tool "debug-restart-frame" (args :description "Restart execution of a (restartable) frame." :kind :write :needs (repl:repl-restart-frame) :group :debug :verbose t)
    (input-schema '("frame" "integer" nil :required t) +connection+)
  (format nil "~A~%" (repl:repl-restart-frame (conn args) (arg-int args "frame"))))

;;; Inspector

(defparameter +inspector+ '("inspector" "string" "Handle from inspect (i3)"))

(defun render-opened (conn root)
  "Open a view with ROOT (#109) and render it with its handle."
  (multiple-value-bind (view handle) (open-inspector conn root)
    (render-inspector view (and handle (inspector-handle-id handle)))))

(define-tool "inspect"
    (args :description "Inspect a value: code to evaluate, or a result id from repl-eval."
          :kind :write :needs (repl:repl-inspect) :group :inspect :verbose t)
    (input-schema '("code" "string" "Expression, or:")
                  '("result" "integer" "repl-eval result id")
                  '("index" "integer" "Value of it (default 0)") +package+ +context+ +connection+)
  (let ((c (conn args)))
    (render-opened
     c
     (cond ((arg-int args "result")
            (let ((result (make-instance 'repl:eval-result :id (arg-int args "result")))
                  (index (arg-int args "index" 0)))
              (lambda () (repl:repl-inspect-result c result index))))
           ((arg-string args "code") (inspect-code-root c (arg-string args "code") (context-keys args)))
           (t (bad-argument "Give code or result"))))))

(define-tool "inspect-part" (args :description "Inspect part n of the current inspector view." :needs (repl:repl-inspect-part) :group :inspect :verbose t)
    (input-schema '("index" "integer" nil :required t) +inspector+ +connection+)
  (multiple-value-bind (view handle)
      (inspector-step (conn args) (arg-string args "inspector") :part (arg-int args "index"))
    (render-inspector view handle)))

(define-tool "inspect-action" (args :description "Run action n of the current inspector view." :kind :write :needs (repl:repl-inspector-action) :group :inspect :verbose t)
    (input-schema '("index" "integer" nil :required t) +inspector+ +connection+)
  (multiple-value-bind (view handle)
      (inspector-step (conn args) (arg-string args "inspector") :action (arg-int args "index"))
    (render-inspector view handle)))

(define-tool "inspect-back" (args :description "Back to the previous inspector view." :needs (repl:repl-inspector-pop) :group :inspect :verbose t)
    (input-schema +inspector+ +connection+)
  (multiple-value-bind (view handle) (inspector-step (conn args) (arg-string args "inspector") :back)
    (if view (render-inspector view handle) (format nil "At the first view~%"))))

(define-tool "inspect-condition" (args :description "Inspect the condition of the innermost debugger level." :needs (repl:repl-inspect-condition) :group :inspect :verbose t) (input-schema +connection+)
  (let ((c (conn args)))
    (render-opened c (lambda () (repl:repl-inspect-condition c)))))

(define-tool "inspect-frame-var" (args :description "Inspect a frame local (var: index from debug-frame-locals)." :needs (repl:repl-inspect-frame-var) :group :inspect :verbose t)
    (input-schema '("frame" "integer" nil :required t) '("var" "integer" nil :required t) +connection+)
  (let ((c (conn args))
        (frame (arg-int args "frame"))
        (var (arg-int args "var")))
    (render-opened c (lambda () (repl:repl-inspect-frame-var c frame var)))))
