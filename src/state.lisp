(in-package #:lisp-mcp)

(defvar *verbose* nil
  "True while a tool call asked for verbose output (argument verbose=true), or
when the server was started with --verbose / LISP_MCP_VERBOSE=1. Terse output
drops hints, long backtraces, diffs of written edits and passing test lines.")

(defvar *default-verbose* nil
  "Server-wide default for *VERBOSE*.")

(defparameter *io-syntax-specials*
  '(*package* *readtable* *read-base* *read-default-float-format* *read-eval* *read-suppress*
    *print-array* *print-base* *print-case* *print-circle* *print-escape* *print-gensym*
    *print-length* *print-level* *print-lines* *print-miser-width* *print-pprint-dispatch*
    *print-pretty* *print-radix* *print-readably* *print-right-margin*)
  "#90: the printer and reader specials. A bordeaux-threads 2 thread starts with
them as WITH-STANDARD-IO-SYNTAX has them (*PRINT-READABLY* T: SBCL prints a
base-string as #A(…), an unreadable object signals). Request and job threads
get the serving thread's values instead.")


;;; Server state: the project root (every path is resolved inside it) and
;;; the named connections to live images.

(define-condition lisp-mcp-error (error) ()
  (:documentation "Root of lisp-mcp's errors: a bad argument, a path outside the root, an
unknown or missing connection, a job error … A tool call reports one as its
result text."))

(define-condition path-outside-root (lisp-mcp-error)
  ((path :initarg :path :reader offending-path)
   (root :initarg :root :reader offending-root))
  (:report (lambda (c s)
             (format s "~A is outside the project root ~A" (offending-path c) (offending-root c)))))

(define-condition path-in-read-only-root (path-outside-root)
  ((read-root :initarg :read-root :reader offending-read-root
              :documentation "The read root the path lies in (a namestring)."))
  (:report (lambda (c s)
             (format s "~A is in the read-only root ~A: only source-outline, source-read and source-check take it"
                     (offending-path c) (offending-read-root c))))
  (:documentation "#172: a path that writes (edit) or is not a read tool's lies in a read root
and outside the session's root. A PATH-OUTSIDE-ROOT, so its handlers still see it."))

(define-condition unknown-connection (lisp-mcp-error)
  ((name :initarg :name :reader connection-name)
   (elsewhere :initarg :elsewhere :initform '() :reader unknown-connection-elsewhere
              :documentation "#118: labels of other sessions that have a connection of that name."))
  (:report (lambda (c s)
             (format s "No connection named ~S; use repl-list, repl-connect or repl-spawn"
                     (connection-name c))
             (alexandria:when-let ((others (unknown-connection-elsewhere c)))
               (if (rest others)
                   ;; #122: with two or more, adopt needs the session's label
                   (format s ". Sessions ~{~A~^, ~} have one: repl-connect ~{adopt=~A~^ or ~} takes one over"
                           others (mapcar (lambda (label) (format nil "~A/~A" label (connection-name c))) others))
                   (format s ". Session ~A has one: repl-connect adopt=~A takes it over"
                           (first others) (connection-name c)))))))

(define-condition no-connection (lisp-mcp-error) ()
  (:report "No live image: call repl-spawn (fresh SBCL; or backend python, node, shell, powershell) or repl-connect (running server) first"))

(define-condition resource-exhausted (lisp-mcp-error)
  ((tool :initarg :tool :reader resource-exhausted-tool)
   (cause :initarg :cause :reader resource-exhausted-cause))
  (:report (lambda (c s)
             (format s "~A stopped: ~A (the input may be nested too deeply or be too large)"
                     (resource-exhausted-tool c) (resource-exhausted-cause c))))
  (:documentation "#82: a tool exhausted the stack or the heap (a STORAGE-CONDITION, which is no ERROR)."))

(define-condition cannot-listen (lisp-mcp-error)
  ((host :initarg :host :reader cannot-listen-host)
   (port :initarg :port :reader cannot-listen-port)
   (cause :initarg :cause :reader cannot-listen-cause))
  (:report (lambda (c s)
             (format s "cannot listen on ~A:~D; is another server there, or a process one started? (~A)"
                     (cannot-listen-host c) (cannot-listen-port c)
                     (substitute #\Space #\Newline (princ-to-string (cannot-listen-cause c))))))
  (:documentation "#192: SERVE-HTTP could not bind its port."))

(define-condition bad-argument (lisp-mcp-error simple-condition) ()
  (:report (lambda (c s)
             (apply #'format s (simple-condition-format-control c) (simple-condition-format-arguments c))))
  (:documentation "A tool argument is missing, malformed or names nothing: the message says which."))

(defun bad-argument (control &rest arguments)
  "#156: signal BAD-ARGUMENT, its message (FORMAT CONTROL ARGUMENTS)."
  (error 'bad-argument :format-control control :format-arguments arguments))

(define-condition backend-missing (lisp-mcp-error)
  ((runtime :initarg :runtime :reader backend-missing-runtime)
   (system :initarg :system :reader backend-missing-system
           :documentation "The repl-protocol backend system of the runtime.")
   (missing :initarg :missing :initform nil :reader backend-missing-dependency
            :documentation "A system it needs that was not found, when that is what failed.")
   (floor :initarg :floor :initform nil :reader backend-missing-floor
          :documentation "The oldest version this server drives, when the installed one is older.")
   (found :initarg :found :initform nil :reader backend-missing-found
          :documentation "The installed version, when it is older than the floor."))
  (:report (lambda (c s)
             (if (backend-missing-floor c)
                 (format s "Backend ~A needs the system ~A ~A or newer; ~A is installed. Install the newer one next to lisp-mcp and call again."
                         (backend-missing-runtime c) (backend-missing-system c)
                         (backend-missing-floor c) (backend-missing-found c))
                 (format s "Backend ~A needs the system ~A, which is not installed where this server finds systems~@[ (its dependency ~A is missing)~]. Install ~A next to lisp-mcp (a cl-repo install root: the launcher's :with list) and call again."
                         (backend-missing-runtime c) (backend-missing-system c)
                         (backend-missing-dependency c) (backend-missing-system c)))))
  (:documentation "0.8.0: the non-Lisp runtimes are optional systems, looked up when asked for."))

(define-condition capability-missing (lisp-mcp-error)
  ((tool :initarg :tool :reader capability-missing-tool)
   (operation :initarg :operation :reader capability-missing-operation
              :documentation "What REPL-NOT-SUPPORTED named: a protocol function or a capability.")
   (capability :initarg :capability :initform nil :reader capability-missing-capability
               :documentation "The repl-protocol capability keyword, or NIL when the operation has none.")
   (connection :initarg :connection :initform nil :reader capability-missing-connection
               :documentation "Connection name, or NIL.")
   (language :initarg :language :initform nil :reader capability-missing-language)
   (offered :initarg :offered :initform '() :reader capability-missing-offered
            :documentation "Capability keywords the connection has.")
   (cause :initarg :cause :initform nil :reader capability-missing-cause))
  (:report (lambda (c s)
             (let ((who (format nil "~:[this connection~;~:*~A~]~@[ (~(~A~))~]"
                                (capability-missing-connection c) (capability-missing-language c))))
               (if (capability-missing-capability c)
                   (format s "~A needs the capability ~(~A~), which ~A does not have."
                           (capability-missing-tool c) (capability-missing-capability c) who)
                   (format s "~A: ~A does not support ~(~A~)."
                           (capability-missing-tool c) who (capability-missing-operation c)))
               (when (capability-missing-offered c)
                 (format s " It offers: ~(~{~A~^, ~}~)." (capability-missing-offered c))))))
  (:documentation "0.8.0: a tool was called on a connection whose runtime cannot do it."))

;;; Tool groups: a server can offer a subset, so one binary runs as a
;;; static code server and a live image server.

(defparameter *tool-groups* '(:source :edit :output :repl :debug :inspect :ui :jobs)
  "Every tool group, in catalog order.")

(defparameter *image-groups* '(:repl :debug :inspect :ui :jobs)
  "Groups that work on a live image; image resources, notifications and the
image arguments of source and edit tools come with them.")

(defparameter *tool-presets*
  '(("all" :source :edit :output :repl :debug :inspect :ui :jobs)
    ("code" :source :edit :output)
    ("image" :repl :debug :inspect :ui :jobs :output))
  "Names for common --tools selections.")

(defstruct (tool-definition (:conc-name tool-def-))
  "#154: one tool, as DEFINE-TOOL made it."
  (name "" :type string)
  (description "" :type string)
  schema                                ; JSON object
  annotations                           ; JSON object or NIL
  handler                               ; (lambda (args)) → text
  (group nil :type keyword)             ; its tool group (*TOOL-GROUPS*)
  ;; 0.14.0 (#43): repl-protocol functions (or capability keywords) it calls
  ;; on a connection, and whether only a Common Lisp image can run it; 0.25.0
  ;; (#148): the image features it needs (*IMAGE-FEATURE-WORDS*). Facts of
  ;; the tool visibility program (visibility.lisp)
  (needs '() :type list)
  (lisp-only nil)
  (image-needs '() :type list)
  ;; seconds before a call continues as a job (jobs.lisp), or NIL: never one
  (job-timeout nil :type (or null (integer 1)))
  ;; T: results are never cut and stored (output.lisp)
  (unbounded nil)
  ;; T: has a terse and a verbose form, and gets the verbose argument
  (verbose nil))

;; #153: the accessors lisp-mcp exports
(setf (documentation 'tool-def-name 'function) "The tool's name, as tools/list gives it."
      (documentation 'tool-def-description 'function) "The tool's description text."
      (documentation 'tool-def-schema 'function) "The tool's input schema, a JSON object (TOOL-SCHEMA adds the common arguments)."
      (documentation 'tool-def-group 'function) "The tool's group keyword (one of *TOOL-GROUPS*)."
      (documentation 'tool-def-annotations 'function) "The tool's MCP annotations, a JSON object, or NIL; read tools carry readOnlyHint.")

(defvar *tools* '() "TOOL-DEFINITIONs, newest first (TOOL-CATALOG gives them in order).")

(defun find-tool (name)
  "The TOOL-DEFINITION named NAME, or NIL."
  (find name *tools* :key #'tool-def-name :test #'string=))

(defun tool-catalog ()
  "Every TOOL-DEFINITION, in the order they were defined."
  (reverse *tools*))

(defun tool-group (name)
  "Group of tool NAME (its DEFINE-TOOL :group)."
  (tool-def-group (or (find-tool name) (bad-argument "No tool named ~S" name))))

(defun parse-tool-groups (spec)
  "Groups selected by SPEC: NIL (all), a list of group keywords, or a comma
list of group and preset names (\"code\", \"image\", \"all\", \"source,edit\")."
  (flet ((unknown (what)
           (bad-argument "Unknown tool group ~S; use ~{~(~A~)~^, ~} or ~{~A~^, ~}"
                         what *tool-groups* (mapcar #'first *tool-presets*))))
    (let ((groups
            (cond ((null spec) *tool-groups*)
                  ((listp spec)
                   (dolist (g spec spec) (unless (member g *tool-groups*) (unknown g))))
                  (t (loop for part in (uiop:split-string spec :separator ",")
                           for name = (string-trim " " part)
                           unless (string= name "")
                             append (or (rest (assoc name *tool-presets* :test #'string-equal))
                                        (let ((g (find name *tool-groups* :test #'string-equal)))
                                          (if g (list g) (unknown name)))))))))
      (when (null groups) (unknown spec))
      ;; catalog order, no duplicates
      (remove-if-not (lambda (g) (member g groups)) *tool-groups*))))

;;; 0.14.0 (#43): tools/list shows the tools a live connection can run
;;; (visibility.lisp); the mode says what happens around that.

(defparameter *tool-list-modes* '(:live :all-until-connected :all)
  "Values of --tool-list (LISP_MCP_TOOL_LIST). :LIVE (the default) lists the
tools some live connection can run, and the tools that need none (lifecycle,
jobs, output, source and edit); with no connection only those.
:ALL-UNTIL-CONNECTED lists every tool until the first connection, then as
:LIVE. :ALL lists every tool always (as before 0.14.0), for a client that
caches the list and ignores notifications/tools/list_changed.")

(defvar *tool-list* :live
  "Tool-list mode of a server made without one (see *TOOL-LIST-MODES*).")

(defvar *server-tool-list* :all
  "#82, #83: the tool-list mode of MAIN (the lisp-mcp executable) when neither
--tool-list nor LISP_MCP_TOOL_LIST says. :ALL: Claude Code tells its agents
that tools which leave the list are gone (they took it for a dropped
server), and gives a running subagent no tool that list_changed adds.")

(defun parse-tool-list (spec)
  "Tool-list mode for SPEC: NIL (*TOOL-LIST*), a keyword, or a name such as \"all\"."
  (let ((mode (cond ((or (null spec) (and (stringp spec) (string= (string-trim " " spec) ""))) *tool-list*)
                    ((symbolp spec) spec)
                    (t (find (string-trim " " spec) *tool-list-modes* :test #'string-equal)))))
    (or (find mode *tool-list-modes*)
        (bad-argument "Unknown tool list ~S; use ~{~(~A~)~^, ~}" spec *tool-list-modes*))))

(defclass lisp-mcp-state ()
  ((root :initarg :root :accessor state-base-root
         :documentation "Directory pathname every tool path is resolved against, unless the
session narrowed it (STATE-ROOT).")
   (read-roots :initarg :read-roots :initform '() :reader state-read-roots
               :documentation "#172: directory truenames source-outline, source-read and source-check
may read by absolute path; edit refuses them; never scanned. Server-wide.")
   (roots :initarg :roots :reader state-roots
          :documentation "#127: directory truenames bounding a Lisp-Mcp-Root, in order; the first
is STATE-BASE-ROOT, the default root.")
   (tool-groups :initarg :tool-groups :initform *tool-groups* :reader state-tool-groups
                :documentation "Tool groups this server offers (see *TOOL-GROUPS*).")
   (spaces :initform (make-hash-table :test #'equal) :reader state-spaces
           :documentation "#118: session key (see SPACE-KEY-OF) → its SESSION-SPACE.")
   (space-counter :initform 0 :accessor state-space-counter)
   (spaces-lock :initform (bt2:make-lock :name "lisp-mcp session spaces") :reader state-spaces-lock)
   (image-indentation :initform '() :accessor state-image-indentation
                      :documentation "(name . spec) hints sent by connected images.")
   (source-cache :initform nil :accessor state-source-cache)
   (index-cache :initarg :index-cache :initform nil :reader state-index-cache
                :documentation "#93: NIL, or the directory the code index of each root is kept in.")
   (outputs :initform '() :accessor state-outputs
            :documentation "STORED-OUTPUT objects, newest first.")
   (output-counter :initform 0 :accessor state-output-counter)
   (jobs :initform '() :accessor state-jobs
         :documentation "JOB objects returned to the client as running, newest first.")
   (job-counter :initform 0 :accessor state-job-counter)
   (job-cv :initform (bt2:make-condition-variable :name "lisp-mcp jobs") :reader state-job-cv)
   (connection-hook :initform nil :accessor state-connection-hook
                    :documentation "NIL, or a function (NAME KIND DATA) CONNECTION-LISTENER
calls for every event of connection NAME, after the MCP notifications. Read when
the event arrives. Set by LISP-MCP/AGENT:MAKE-LISP-TOOLS (H4b image events).")
   (job-hook :initform nil :accessor state-job-hook
             :documentation "NIL, or a function (JOB) FINISH-JOB calls when a detached JOB
has ended. Set by LISP-MCP/AGENT:MAKE-LISP-TOOLS (H4b image events).")
   ;; 0.14.0 (#43): which tools tools/list shows (visibility.lisp)
   (tool-list :initarg :tool-list :initform :live :reader state-tool-list
              :documentation "A *TOOL-LIST-MODES* keyword.")
   (visibility-lock :initform (bt2:make-lock :name "lisp-mcp tool visibility") :reader state-visibility-lock)
   (server :initform nil :accessor state-server
           :documentation "The MCP-SERVER serving this state, told when its tool list changes; NIL for an agent tool source.")
   (log-sessions :initform (make-hash-table :test #'equal) :reader state-log-sessions
                 :documentation "#117: client sessions (MCP:*MCP-SESSION* keys) that sent logging/setLevel. Only
they get log messages: a client that did not ask prints them in its console.")
   (session-timeout :initform nil :accessor state-session-timeout
                    :documentation "#118: seconds an idle client session lives on the transport (SERVE-HTTP), or NIL.")
   (lock :initform (bt2:make-lock :name "lisp-mcp state") :reader state-lock))
  (:documentation "State of one lisp-mcp server or agent tool source: the root, the session spaces
(image connections, channels, tool visibility), stored outputs and jobs."))

;; #153: the readers and accessors lisp-mcp exports
(setf (documentation 'state-lock 'function) "STATE's lock (not recursive): hold it to read or change its connections and jobs."
      (documentation 'state-jobs 'function) "STATE's JOBs returned to the client as running, newest first. Use with the state lock held."
      (documentation 'state-tool-groups 'function) "The tool groups STATE offers, in catalog order (see *TOOL-GROUPS*)."
      (documentation 'state-connection-hook 'function) "NIL, or a function (NAME KIND DATA) called for every event of connection NAME of STATE."
      (documentation 'state-job-hook 'function) "NIL, or a function (JOB) called when a detached JOB of STATE has ended.")

;;; #118: session spaces. Over HTTP one server serves many client sessions;
;;; each has its own connections, default connection, channels, dead marks and
;;; tool visibility, so two sessions can both spawn "img". The functions below
;;; (STATE-CONNECTIONS, STATE-DEFAULT-CONNECTION …) answer for the current
;;; space: the one *SPACE* names (an image listener, a job worker), else the
;;; one of the request's session (MCP:*MCP-SESSION*). Stdio, an agent tool
;;; source and clients that send no session id have the default space (key NIL).

(defstruct (connection-entry (:conc-name entry-))
  "#155: one connection of a session space and what is kept about it."
  (name "" :type string)
  connection
  (language nil)                        ; asked once (CONNECTION-LANGUAGE)
  (traced '())                          ; :trace entries since its last result, newest first
  (dead nil)                            ; why the image ended it, or NIL while it lives
  ;; #220 (idle.lisp): (backend-name . directory) of an image repl-spawn started
  (origin nil)
  (last-used (get-universal-time))
  (saved nil)                           ; NIL, :SAVING, or its SAVED-IMAGE
  (retry-at 0)                          ; not saved before this time
  (note nil)                            ; told with the next result
  (image-lock (bt2:make-lock :name "lisp-mcp image") :read-only t))                           ; why the image ended it, or NIL while it lives

;; #153: the accessors lisp-mcp exports
(setf (documentation 'entry-name 'function) "The name the entry's connection is registered under."
      (documentation 'entry-connection 'function) "The entry's REPL-PROTOCOL connection.")

(defstruct (session-space (:conc-name space-) (:constructor make-session-space (key label)))
  (key nil :read-only t)
  (label "default" :read-only t)
  ;; #155: name → CONNECTION-ENTRY
  (entries (make-hash-table :test #'equal))
  (default nil)
  (channels (make-hash-table :test #'equal))
  ;; name → visibility facts; the visibility program's, under its own lock
  (connection-facts (make-hash-table :test #'equal))
  (visibility nil)
  (root nil)
  (ended nil)
  (last-seen (get-universal-time))
  ;; 0.25.0 (#148): clientInfo.name of the session's initialize (the caller the
  ;; ui tools bind as stack-ui:*ui-agent*), and the lisp-ui:// URIs a watcher
  ;; thread of this session polls
  (client-name nil)
  (ui-watches '()))

(defvar *space* nil
  "#118: the SESSION-SPACE an image listener or a job worker acts for; NIL in a
request, whose session names it.")

(defvar *request-root* nil
  "#118: the root the current HTTP request asked for (header Lisp-Mcp-Root), a
directory pathname inside the server's root, or NIL.")

(defun space-key-of (session)
  "The space key of MCP session SESSION: its id string; NIL (the default space)
for stdio and for a request without a session id (a one-off key)."
  (and (stringp session) session))

(defun find-space (state key &key create)
  "STATE's space for KEY; made with CREATE."
  (bt2:with-lock-held ((state-spaces-lock state))
    (or (gethash key (state-spaces state))
        (and create
             (setf (gethash key (state-spaces state))
                   (make-session-space key (if key
                                               (format nil "s~D" (incf (state-space-counter state)))
                                               "default")))))))

(defun current-space (&optional (state *state*))
  "The session space calls act in now (see *SPACE*). A request marks its
space seen, and records the root it asked for."
  (if (and *space* (eq *space* (find-space state (space-key *space*))))
      *space*
      (let ((space (find-space state (space-key-of mcp:*mcp-session*) :create t)))
        (setf (space-last-seen space) (get-universal-time))
        (when *request-root* (setf (space-root space) *request-root*))
        space)))

(defun all-spaces (&optional (state *state*))
  "STATE's session spaces, default first, then by label."
  (bt2:with-lock-held ((state-spaces-lock state))
    (sort (loop for s being the hash-values of (state-spaces state) collect s)
          (lambda (a b) (cond ((null (space-key a)) (not (null (space-key b))))
                              ((null (space-key b)) nil)
                              (t (< (parse-integer (space-label a) :start 1)
                                    (parse-integer (space-label b) :start 1))))))))

(defun all-connections (&optional (state *state*))
  "Every connection of every session space of STATE."
  (loop for space in (all-spaces state)
        append (bt2:with-lock-held ((state-lock state))
                 (loop for e being the hash-values of (space-entries space)
                       collect (entry-connection e)))))

(defun state-entries (state)
  "#155: name → CONNECTION-ENTRY of the current space. Use with the state lock held."
  (space-entries (current-space state)))

(defun state-default-connection (state)
  "Name of the default connection of STATE's current session space, or NIL."
  (space-default (current-space state)))

(defun (setf state-default-connection) (name state) (setf (space-default (current-space state)) name))

(defun state-channels (state) (space-channels (current-space state)))

(defun state-connection-facts (state) (space-connection-facts (current-space state)))

(defun state-visibility (state) (space-visibility (current-space state)))

(defun (setf state-visibility) (program state) (setf (space-visibility (current-space state)) program))

(defun state-root (state)
  "The root STATE's tools resolve paths against: the one the request or its
session asked for (#118, inside the server's), else the server's."
  (or *request-root*
      (space-root (current-space state))
      (state-base-root state)))

(defvar *state* nil "The LISP-MCP-STATE of the running server.")

(defun root-truenames (root)
  "#127: ROOT, a pathname designator or a non-empty list of them, as a list of
directory truenames in order, without duplicates (the first occurrence stays).
Signals BAD-ARGUMENT for an empty list or a root that is not an existing directory."
  (let ((roots (if (consp root) root (list root))))
    (remove-duplicates
     (mapcar (lambda (r)
               (let* ((dir (and (or (stringp r) (pathnamep r))
                                (uiop:directory-exists-p (uiop:ensure-directory-pathname r))))
                      (true (and dir (ignore-errors (truename dir)))))
                 (if true
                     (uiop:ensure-directory-pathname true)
                     (bad-argument "Root ~A is not an existing directory" r))))
             roots)
     :test #'uiop:pathname-equal :from-end t)))

(defun index-cache-directory (designator)
  "#93: DESIGNATOR (a pathname, a native namestring, NIL) as an absolute
directory pathname, or NIL for NIL or a blank string."
  (let ((p (if (stringp designator)
               (let ((s (string-trim " " designator)))
                 (and (plusp (length s)) (uiop:parse-native-namestring s)))
               designator)))
    (and p (uiop:ensure-directory-pathname (uiop:merge-pathnames* p (uiop:getcwd))))))

(defun make-state (&key (root (uiop:getcwd)) read-roots tool-groups tool-list index-cache)
  "State rooted at ROOT: a directory, or a list of directories (#127) whose first
is the default root; a Lisp-Mcp-Root must lie inside one of them. #172:
READ-ROOTS, a list of directories (default none), the read tools may read.
#93: INDEX-CACHE (a directory, default NIL: off) keeps each root's code index
in a file there."
  (let ((roots (root-truenames root)))
    (make-instance 'lisp-mcp-state :root (first roots) :roots roots
                                   :read-roots (and read-roots (root-truenames read-roots))
                                   :tool-groups (parse-tool-groups tool-groups)
                                   :tool-list (parse-tool-list tool-list)
                                   :index-cache (index-cache-directory index-cache))))

(defun group-on-p (group &key (state *state*))
  "True when STATE offers tool group GROUP (a keyword)."
  (and (member group (state-tool-groups state)) t))

(defun image-tools-p (&key (state *state*))
  "True when any live image group is on."
  (and (intersection *image-groups* (state-tool-groups state)) t))

;;; #159: resource templates, one form each, registered by group.

(defvar *resource-templates* '()
  "#159: (name group function) of each DEFINE-RESOURCE-TEMPLATE, in order of
definition; FUNCTION makes the template.")

(defparameter *resource-template-groups* '(:source :image :ui :jobs :output)
  "#159: the order REGISTER-RESOURCES offers the groups' templates in.")

(defun uri-template-variables (uri)
  "Names of the {var} and {+var} variables of URI template URI, in order."
  (loop with start = 0
        for open = (position #\{ uri :start start)
        while open
        collect (let ((close (position #\} uri :start open)))
                  (setf start close)
                  (string-left-trim "+" (subseq uri (1+ open) close)))))

(defmacro define-resource-template (uri (&key name group description complete) &body body)
  "#159: the resource template URI, a text/plain resource of GROUP (one of
*RESOURCE-TEMPLATE-GROUPS*). BODY runs with each URI variable bound (as a
symbol of its name) to its value and gives the text; this server's errors
become MCP errors. COMPLETE, a function (name value), completes a variable."
  (let ((vars (gensym "VARS"))
        (bindings (mapcar (lambda (v) (intern (string-upcase v))) (uri-template-variables uri))))
    `(progn
       (setf *resource-templates*
             (append (remove ,name *resource-templates* :key #'first :test #'string=)
                     (list (list ,name ,group
                                 (lambda ()
                                   (mcp:make-mcp-resource-template
                                    ,uri :name ,name :mime-type "text/plain" :description ,description
                                    ,@(when complete `(:complete ,complete))
                                    :handler (lambda (uri ,vars)
                                               (declare (ignore uri))
                                               (resource-text
                                                (lambda ()
                                                  (let ,(loop for symbol in bindings
                                                              for v in (uri-template-variables uri)
                                                              collect `(,symbol (cdr (assoc ,v ,vars :test #'string=))))
                                                    ,@body))))))))))
       ,name)))

(defun resource-group-on-p (group &key (state *state*))
  "True when this server offers GROUP's resources: :IMAGE with an image tool group."
  (if (eq group :image) (image-tools-p :state state) (group-on-p group :state state)))

(defun path-inside-p (pathname directory)
  "True when PATHNAME's name starts with DIRECTORY's and has no up or back step."
  (let ((name (namestring pathname))
        (prefix (namestring directory)))
    (and (>= (length name) (length prefix))
         (string= prefix name :end2 (length prefix))
         (not (member :up (pathname-directory pathname)))
         (not (member :back (pathname-directory pathname)))
         (not (search "/../" name)))))

(defun path-bound (pathname &key (state *state*))
  "#172: the directory bounding PATHNAME: the session root when it holds it (the
session root wins), else the read root that does, else NIL."
  (let ((root (state-root state)))
    (if (path-inside-p pathname root)
        root
        (find-if (lambda (r) (path-inside-p pathname r)) (state-read-roots state)))))

(defun lands-inside-p (pathname bound)
  "#208: true when PATHNAME, a file not made yet, would be made in BOUND: the
true name of the nearest directory above it that exists is there, and it is no
link (to a file that is not there)."
  (let ((directory (loop for d = (uiop:pathname-directory-pathname pathname)
                           then (uiop:pathname-parent-directory-pathname d)
                         for true = (uiop:directory-exists-p d)
                         when true return (truename true)
                         when (uiop:pathname-equal d (uiop:pathname-parent-directory-pathname d)) return nil)))
    (and directory
         (path-inside-p directory bound)
         (not (cl-stack-pathlib:symlink-p pathname)))))

(defun resolve-project-path (path &key (state *state*) (must-exist t) (access :write))
  "Absolute pathname for PATH (relative to the root, or absolute inside it).
Containment is checked before existence, and again on the truename so a
symlink cannot point outside the root; for a file not made yet, on the place
it would land (LANDS-INSIDE-P). #175: a path that is outside by its
spelling but inside once resolved (an absolute path through a symlink, such
as macOS /var -> /private/var) is inside: the file's true name, or for a file
not made yet its directory's. #172: with ACCESS :READ an absolute path inside
a read root is accepted too (checked the same way against that read root);
with the default :WRITE such a path signals PATH-IN-READ-ONLY-ROOT."
  (check-type access (member :read :write))
  (let* ((root (state-root state))
         (root-name (namestring root))
         (full (uiop:merge-pathnames* (uiop:parse-native-namestring path) root))
         (bound (path-bound full :state state)))
    (flet ((resolved (p)
             (or (probe-file p)
                 (let ((directory (probe-file (uiop:pathname-directory-pathname p))))
                   (and directory (merge-pathnames (file-namestring p) directory))))))
      (unless bound
        (let ((true (resolved full)))
          (setf bound (and true (path-bound true :state state)))
          (if bound
              (setf full true)
              (error 'path-outside-root :path path :root root-name))))
      (unless (or (uiop:pathname-equal bound root) (eq access :read))
        (error 'path-in-read-only-root :path path :root root-name :read-root (namestring bound)))
      (let ((true (probe-file full)))
        (cond (true
               (unless (path-inside-p true bound) (error 'path-outside-root :path path :root root-name))
               true)
              (must-exist (bad-argument "No such file: ~A" path))
              ((lands-inside-p full bound) full)
              (t (error 'path-outside-root :path path :root root-name)))))))

(defun relative-name (pathname &key (state *state*))
  (let ((root (namestring (state-root state)))
        (name (namestring pathname)))
    (if (and (>= (length name) (length root)) (string= root name :end2 (length root)))
        (subseq name (length root))
        name)))

(defparameter *no-repository-file-limit* 2000
  "#138: a file with neither a repository nor an .asd above it reads the root's
files only when the root holds at most this many Lisp files; else its own
directory's.")

(defun asd-directory-p (directory)
  (and (uiop:directory-files directory "*.asd") t))

(defun project-directory (pathname &key (state *state*))
  "#82: the repository PATHNAME is in: the nearest directory, from PATHNAME's
up to the root, that holds .git (a directory, or a file in a worktree).
Edits, locators and source-check read the files there, not every file under
a root that holds many repositories. #138: with no .git below the root, the
root when it has one; else the nearest directory with an .asd; else the root
if it holds at most *NO-REPOSITORY-FILE-LIMIT* Lisp files, else PATHNAME's
own directory (a home-directory root holds thousands). #172: a file in a read
root (outside the session root) gets the nearest directory up to that read
root with .git, else with an .asd, else its own: never the session root."
  (let* ((root (state-root state))
         (own (uiop:pathname-directory-pathname pathname))
         (bound (path-bound pathname :state state))
         (system nil))
    (when (and bound (not (uiop:pathname-equal bound root)))
      (loop for dir = own then (uiop:pathname-parent-directory-pathname dir)
            while (uiop:subpathp dir bound)
            when (probe-file (merge-pathnames ".git" dir))
              do (return-from project-directory dir)
            when (and (null system) (asd-directory-p dir))
              do (setf system dir)
            until (uiop:pathname-equal dir bound))
      (return-from project-directory (or system own)))
    (loop for dir = own then (uiop:pathname-parent-directory-pathname dir)
          while (and (uiop:subpathp dir root) (not (uiop:pathname-equal dir root)))
          when (probe-file (merge-pathnames ".git" dir))
            do (return-from project-directory dir)
          when (and (null system) (asd-directory-p dir))
            do (setf system dir))
    (cond ((probe-file (merge-pathnames ".git" root)) root)
          (system)
          ((asd-directory-p root) root)
          ((lisp-files-at-most-p root *no-repository-file-limit* :state state) root)
          (t own))))

;;; Connections

(defun add-connection (name conn &key (state *state*) (prefix "connection") origin)
  "Register CONN as NAME (now the default) and route its events to the client.
NAME NIL: a fresh PREFIX-N name, picked under the same lock as the
registration, so two spawns at once (#90, concurrent tool calls) get two names.
Its capabilities and language become visibility facts (NOTE-CONNECTION).
ORIGIN (#220): (backend-name . directory) of an image that may be saved when
it is idle. → CONN, and the name."
  (let ((name (bt2:with-lock-held ((state-lock state))
                (let ((name (or name (fresh-connection-name-locked prefix state))))
                  (setf (gethash name (state-entries state)) (make-connection-entry :name name :connection conn :origin origin)
                        (state-default-connection state) name)
                  name))))
    (watch-connection name conn)
    (note-connection name conn :state state)
    (values conn name)))

(defun remove-connection (name &key (state *state*))
  "Forget connection NAME of the current session space, and its channels; another
connection becomes the default if NAME was. It does not disconnect."
  (bt2:with-lock-held ((state-lock state))
    (let ((conn (alexandria:when-let ((entry (gethash name (state-entries state))))
                  (entry-connection entry))))
      ;; channels die with their connection
      (loop for channel-name in (loop for k being the hash-keys of (state-channels state)
                                        using (hash-value ch)
                                      when (eq (repl:repl-channel-connection ch) conn) collect k)
            do (remhash channel-name (state-channels state))))
    (remhash name (state-entries state))
    (when (equal (state-default-connection state) name)
      (setf (state-default-connection state)
            (loop for k being the hash-keys of (state-entries state) return k))))
  (note-connection name nil :state state))

(defun space-live-p (space &key (state *state*))
  "#118: true while SPACE's client session lasts (the default space always): not
ended with DELETE (SERVE-HTTP sees it), and not idle past the transport's
session timeout."
  (or (null (space-key space))
      (and (not (space-ended space))
           (let ((timeout (state-session-timeout state)))
             (or (null timeout)
                 (<= (- (get-universal-time) (space-last-seen space)) timeout))))))

(defun sessions-with-connection (name &key (state *state*))
  "Labels of the session spaces other than the current one with a connection NAME."
  (let ((mine (current-space state)))
    (loop for space in (all-spaces state)
          when (and (not (eq space mine))
                    (bt2:with-lock-held ((state-lock state))
                      (nth-value 1 (gethash name (space-entries space)))))
            collect (space-label space))))

(defun other-session-images (&key (state *state*))
  "#118: ((name label live-p idle-seconds) …), the connections of the other
session spaces, by session then name."
  (let ((mine (current-space state))
        (now (get-universal-time)))
    (loop for space in (all-spaces state)
          unless (eq space mine)
            append (let ((live (space-live-p space :state state))
                         (idle (- now (space-last-seen space))))
                     (mapcar (lambda (name) (list name (space-label space) live idle))
                             (sort (bt2:with-lock-held ((state-lock state))
                                     (alexandria:hash-table-keys (space-entries space)))
                                   #'string<))))))

(defun adopt-connection (name &key from new-name (state *state*))
  "#118: move connection NAME of another session space (the one labelled FROM,
when several have it) into the current one, as NEW-NAME (default NAME), now
its default. Its entry (dead mark, language, trace entries) and channels move
with it; its events go to this session from now on. → the connection, its name
here and the label of the session it came from."
  (let* ((mine (current-space state))
         (target (or new-name name))
         (candidates (loop for space in (all-spaces state)
                           when (and (not (eq space mine))
                                     (or (null from) (string-equal from (space-label space)))
                                     (bt2:with-lock-held ((state-lock state))
                                       (nth-value 1 (gethash name (space-entries space)))))
                             collect space)))
    (cond ((null candidates)
           (bad-argument "No other session has a connection named ~S~@[ (session ~A)~]; repl-list shows them" name from))
          ((rest candidates)
           (bad-argument "Sessions ~{~A~^, ~} each have ~S: adopt LABEL/~:*~A" (mapcar #'space-label candidates) name)))
    (let* ((from-space (first candidates))
           (entry (bt2:with-lock-held ((state-lock state))
                    (when (nth-value 1 (gethash target (space-entries mine)))
                      (bad-argument "This session already has a connection named ~S: pass name to adopt it under another" target))
                    (let* ((entry (gethash name (space-entries from-space)))
                           (conn (entry-connection entry)))
                      (remhash name (space-entries from-space))
                      (setf (entry-name entry) target
                            (gethash target (space-entries mine)) entry)
                      (loop for (channel-name . channel) in (loop for k being the hash-keys of (space-channels from-space)
                                                                    using (hash-value ch)
                                                                  when (eq (repl:repl-channel-connection ch) conn)
                                                                    collect (cons k ch))
                            do (remhash channel-name (space-channels from-space))
                               (setf (gethash channel-name (space-channels mine)) channel))
                      (when (equal (space-default from-space) name)
                        (setf (space-default from-space)
                              (loop for k being the hash-keys of (space-entries from-space) return k)))
                      (setf (space-default mine) target)
                      entry)))
           (conn (entry-connection entry)))
      (let ((*space* from-space)) (note-connection name nil :state state))
      (let ((*space* mine))
        ;; #220: one on disk is started, and watched, by the next call on it
        (unless (entry-saved entry)
          (watch-connection target conn)
          (unless (entry-dead entry)
            (note-connection target conn :state state))))
      (values conn target (space-label from-space)))))

(defun note-entry-used (entry state)
  "#220: ENTRY's image was used now."
  (bt2:with-lock-held ((state-lock state))
    (setf (entry-last-used entry) (get-universal-time))))

(defun find-connection (&optional name (state *state*))
  "Connection NAME, or the default one, of the current session space. #220: an
idle image that is on disk is started again first."
  (multiple-value-bind (entry saved name)
      (bt2:with-lock-held ((state-lock state))
        (let* ((name (or name (state-default-connection state)))
               (entry (and name (gethash name (state-entries state)))))
          ;; under one lock with the look at SAVED: the sweeper cannot claim it after this
          (when entry (setf (entry-last-used entry) (get-universal-time)))
          (values entry (and entry (entry-saved entry)) name)))
    (cond (saved (resume-image entry state))
          (entry (entry-connection entry))
          ((null name) (error 'no-connection))
          (t (error 'unknown-connection :name name
                                        :elsewhere (sessions-with-connection name :state state))))))

(defun connection-entry-of (conn state)
  "#155: CONN's entry in the current space, or NIL. Call with the state lock held."
  (loop for entry being the hash-values of (state-entries state)
        when (eq (entry-connection entry) conn) return entry))

(defun registered-name (conn &key (state *state*))
  "The name CONN is registered under, or NIL."
  (bt2:with-lock-held ((state-lock state))
    (alexandria:when-let ((entry (connection-entry-of conn state)))
      (entry-name entry))))

(defun connection-named (name &key (state *state*))
  "Connection NAME of the current session space, or NIL."
  (bt2:with-lock-held ((state-lock state))
    (alexandria:when-let ((entry (gethash name (state-entries state))))
      (entry-connection entry))))

(defun note-connection-language (name language &key (state *state*))
  "Keep LANGUAGE as connection NAME's (CONNECTION-LANGUAGE asks no more)."
  (bt2:with-lock-held ((state-lock state))
    (alexandria:when-let ((entry (gethash name (state-entries state))))
      (setf (entry-language entry) language))))

(defun connection-language (conn &key (state *state*))
  "Language keyword of CONN's runtime (:COMMON-LISP, :PYTHON, :JAVASCRIPT,
:SHELL, :POWERSHELL), :UNKNOWN when it does not say. Asked once per
registered connection."
  (or (bt2:with-lock-held ((state-lock state))
        (alexandria:when-let ((entry (connection-entry-of conn state)))
          (entry-language entry)))
      (let ((language (or (repl:connection-info-language (repl:repl-connection-info conn))
                          :unknown)))
        (bt2:with-lock-held ((state-lock state))
          (alexandria:when-let ((entry (connection-entry-of conn state)))
            (setf (entry-language entry) language)))
        language)))

(defun lisp-connection-p (conn &key (state *state*))
  "True when CONN is a Common Lisp image: Lisp forms, packages and ASDF apply."
  (eq (connection-language conn :state state) :common-lisp))

(defun require-lisp-connection (conn tool what)
  "Signal BAD-ARGUMENT unless CONN is a Lisp image: TOOL does WHAT, which is Lisp only."
  (unless (lisp-connection-p conn)
    (bad-argument "~A ~A, which needs a Common Lisp image; ~:[this connection~;~:*~A~] is a ~(~A~) session."
                  tool what (registered-name conn) (connection-language conn))))

;;; Trace entries (:trace events) wait here for the next result of their connection.

(defparameter *trace-entries-kept* 200
  "Trace entries kept per connection between results; older ones are dropped.")

(defun note-trace (name entry &key (state *state*))
  (bt2:with-lock-held ((state-lock state))
    (alexandria:when-let ((connection (gethash name (state-entries state))))
      (let ((entries (cons entry (entry-traced connection))))
        (setf (entry-traced connection)
              (if (> (length entries) *trace-entries-kept*)
                  (subseq entries 0 *trace-entries-kept*)
                  entries))))))

(defun take-trace (name &key (state *state*))
  "Trace entries of connection NAME since the last call, oldest first."
  (bt2:with-lock-held ((state-lock state))
    (alexandria:when-let ((connection (gethash name (state-entries state))))
      (prog1 (reverse (entry-traced connection))
        (setf (entry-traced connection) '())))))

(defun find-channel (name &key (state *state*))
  (bt2:with-lock-held ((state-lock state))
    (let ((channel (or (gethash name (state-channels state))
                       (bad-argument "No channel named ~S; use repl-channel-open" name))))
      ;; #220: a call on a channel uses its image too
      (alexandria:when-let ((entry (connection-entry-of (repl:repl-channel-connection channel) state)))
        (setf (entry-last-used entry) (get-universal-time)))
      channel)))

(defun add-channel (name channel &key (state *state*))
  "Register CHANNEL as NAME, or with NAME NIL as a fresh channel-N name picked
under the same lock (#90). → the name."
  (bt2:with-lock-held ((state-lock state))
    (let ((name (or name (loop for i from 1
                               for name = (format nil "channel-~D" i)
                               unless (gethash name (state-channels state)) return name))))
      (setf (gethash name (state-channels state)) channel)
      name)))

(defun fresh-connection-name-locked (prefix state)
  "A PREFIX-N name no connection of STATE has. Call with the state lock held."
  (loop for i from 1
        for name = (format nil "~A-~D" prefix i)
        unless (gethash name (state-entries state)) return name))

(defun connections-snapshot (&key (state *state*))
  "#90: ((name . connection) …) sorted by name, and the default name, read under
the state lock: callers then talk to the images without holding it."
  (bt2:with-lock-held ((state-lock state))
    (values (sort (loop for entry being the hash-values of (state-entries state)
                        collect (cons (entry-name entry) (entry-connection entry)))
                  #'string< :key #'car)
            (state-default-connection state))))

(defun channels-snapshot (&key (state *state*))
  "#90: ((name . channel) …) sorted by name, read under the state lock."
  (bt2:with-lock-held ((state-lock state))
    (sort (loop for name being the hash-keys of (state-channels state) using (hash-value ch)
                collect (cons name ch))
          #'string< :key #'car)))
