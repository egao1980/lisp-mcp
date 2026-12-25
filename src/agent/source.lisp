(in-package #:lisp-mcp/agent)

;;; LISP-TOOLS (H4a): lisp-mcp's tools as an ai-agent-protocol tool source.
;;; A call runs the same handler the MCP server registers (with the same
;;; output bounding and background jobs), in-process, with LISP-MCP:*STATE*
;;; bound to the source's own state: no JSON-RPC, no second process. Tool
;;; names, schemas, descriptions and result texts are lisp-mcp's.
;;;
;;; Permission resources: code-taking tools scan their code with
;;; LISP-MCP:FORM-RESOURCES; path tools give "path:<relative>" (as
;;; agent-tools' file tools do); load/test give "system:<name>";
;;; debug-invoke-restart gives "restart:<name>". :OBSERVE mode lists only
;;; read tools plus the code tools, and refuses code that scans outside
;;; "lisp:pure" / "lisp:reads *" (plus OBSERVE-ALLOW globs).
;;;
;;; The class, its readers and the constants are the H4a contract.

(defparameter +code-tools+ '("repl-eval" "debug-eval-in-frame" "inspect")
  "Tools whose `code` argument is scanned; without :NEEDS-APPROVAL NIL they ask
only when the scan is not observe-safe (inspect: only when it has code).")

(defparameter +approval-tools+
  '("repl-spawn" "repl-connect" "repl-compile" "repl-load-system" "repl-run-tests"
    "debug-invoke-restart" "debug-step" "debug-restart-frame" "debug-return-from-frame"
    "inspect-action"
    ;; 0.8.0: it wraps the session's functions
    "repl-trace")
  "Tools that always ask when :NEEDS-APPROVAL is true and no rule decides.")

(defparameter +observe-tools+
  '("repl-eval" "debug-eval-in-frame" "inspect" "repl-connect" "repl-disconnect")
  "Write-kind tools an :OBSERVE source still offers, besides every read-kind
tool (lisp-mcp's readOnlyHint). The code tools among them are scan-gated.")

(defclass lisp-tools ()
  ((root :initarg :root :reader lisp-tools-root
         :documentation "Project root directory (a pathname, its truename).")
   (groups :initarg :groups :reader lisp-tools-groups
           :documentation "lisp-mcp tool group keywords, in catalog order.")
   (names :initarg :names :reader lisp-tools-names
          :documentation "Tool names this source offers, in lisp-mcp catalog order.")
   (mode :initarg :mode :initform :full :reader lisp-tools-mode
         :type (member :full :observe))
   (observe-allow :initarg :observe-allow :initform '() :reader lisp-tools-observe-allow
                  :documentation "Extra resource globs :OBSERVE mode accepts.")
   (needs-approval :initarg :needs-approval :initform t :reader lisp-tools-needs-approval)
   (policy :initarg :policy :reader lisp-tools-policy
           :documentation "#160: the STACK-POLICY:POLICY that decides allow / ask / refuse
of a call (%PERMISSION-POLICY).")
   (package :initarg :package :initform "cl-user" :reader lisp-tools-package
            :documentation "Package for scanning code that names none.")
   (state :initarg :state :reader lisp-tools-state
          :documentation "The LISP-MCP::LISP-MCP-STATE every call binds.")
   (closed :initform nil :accessor %closed :reader lisp-tools-closed-p)
   ;; H4b (src/agent/events.lisp)
   (image-events :initarg :image-events :initform t :reader lisp-tools-image-events-p
                 :documentation "True: debugger entries outside a tool call and the ends
of detached jobs become IMAGE-EVENTs (queued, and passed to ON-IMAGE-EVENT).")
   (on-image-event :initarg :on-image-event :initform nil :accessor lisp-tools-on-image-event
                   :documentation "NIL, or a function (TOOLS EVENT) called on the thread
that produced EVENT (the wire's reader thread, or a job's worker), after it is
queued. It must not block and must not call this source's image tools.")
   (events :initform '() :accessor %events
           :documentation "Queued IMAGE-EVENTs, oldest first (under the state's lock)."))
  (:documentation "lisp-mcp's source, edit, output, repl, debug, inspect and
job tools as an ai-agent-protocol tool source."))

(defun lisp-tools-p (x)
  "True if X is a LISP-TOOLS tool source."
  (typep x 'lisp-tools))

;;; Catalog

(defun %entry (name)
  "lisp-mcp's TOOL-DEFINITION of NAME."
  (lm::find-tool name))

(defun %catalog (state)
  "Tool names of STATE's groups, in lisp-mcp registration order."
  (loop for tool in (lm::tool-catalog)
        when (lm::group-on-p (lm::tool-def-group tool) :state state)
          collect (lm::tool-def-name tool)))

(declaim (ftype function %install-image-hooks)) ; events.lisp

(defun make-lisp-tools (&key (root (uiop:getcwd)) groups (tools :all) (mode :full) observe-allow
                          (needs-approval t) (package "cl-user")
                          (image-events t) on-image-event tool-list)
  "A LISP-TOOLS rooted at ROOT (a directory that must exist). GROUPS selects
lisp-mcp tool groups like its --tools (NIL = all, a keyword list, or a comma
string with presets \"code\" / \"image\" / \"all\"). TOOLS is :ALL (the
default: every tool of the groups) or a list of names to keep; NIL keeps none.
MODE is :FULL or :OBSERVE. Unknown groups, tool names or
modes → ERROR. H4b: IMAGE-EVENTS (default T) turns on IMAGE-EVENTs;
ON-IMAGE-EVENT is called with (TOOLS EVENT) for each (see events.lisp).
TOOL-LIST (0.14.0) is lisp-mcp's --tool-list: which of the tools
LIST-AGENT-TOOLS shows (default LISP-MCP::*TOOL-LIST*, :LIVE)."
  (check-type mode (member :full :observe))
  (let ((dir (probe-file (uiop:ensure-directory-pathname root))))
    (unless (and dir (uiop:directory-pathname-p dir))
      (lm::bad-argument "lisp-tools root ~A is not an existing directory" root))
    (let* ((state (lm::make-state :root dir :tool-groups groups :tool-list tool-list)) ; unknown group → BAD-ARGUMENT
           (catalog (%catalog state)))
      (unless (or (eq tools :all) (listp tools))
        (lm::bad-argument "lisp-tools :tools must be :ALL or a list of tool names, not ~S" tools))
      (dolist (name (if (eq tools :all) '() tools))
        (unless (member name catalog :test #'equal)
          (lm::bad-argument "Unknown tool ~S for groups ~{~(~A~)~^, ~}" name (lm::state-tool-groups state))))
      ;; repl-spawn starts images through process-protocol, as the MCP server does
      (process-backend-uiop:use-uiop-process-backend)
      (let* ((policy (%permission-policy observe-allow))
             (source
               (make-instance 'lisp-tools
                              :root (lm:state-root state)
                              :groups (lm::state-tool-groups state)
                              :names (remove-if-not (lambda (name)
                                                      (and (or (eq tools :all) (member name tools :test #'equal))
                                                           (or (eq mode :full) (%observe-offers-p policy name))))
                                                    catalog)
                              :mode mode
                              :observe-allow observe-allow
                              :needs-approval needs-approval
                              :policy policy
                              :package package
                              :image-events image-events
                              :on-image-event on-image-event
                              :state state)))
        (when image-events (%install-image-hooks source))
        source))))

(defun %offered-p (tools name)
  (and (member name (lisp-tools-names tools) :test #'equal) t))

;;; Arguments

(defun %blank-p (string)
  (or (null string) (every (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return))) string)))

(defun %decode-arguments (arguments)
  "ARGUMENTS (a JSON object string or a string-keyed hash table) → an EQUAL
hash table. NIL or a blank string count as {}."
  (let ((value (typecase arguments
                 (hash-table arguments)
                 (null (make-hash-table :test #'equal))
                 (string
                  (if (%blank-p arguments)
                      (make-hash-table :test #'equal)
                      (handler-case (json:decode arguments)
                        (json:json-error (c)
                          (error 'agent:tool-input-error
                                 :message (format nil "arguments are not valid JSON (~A); send one JSON object with named keys" c))))))
                 (t arguments))))
    (unless (hash-table-p value)
      (error 'agent:tool-input-error :message "arguments must be a JSON object with named keys"))
    (if (eq (hash-table-test value) 'equal)
        value
        (let ((copy (make-hash-table :test #'equal)))
          (maphash (lambda (k v) (setf (gethash (string k) copy) v)) value)
          copy))))

;;; Permission resources

(defun %foreign-language (tools args)
  "The language keyword (:PYTHON, :SHELL …) of the connection a call with ARGS
runs on, when it is not a Lisp image; NIL for a Lisp image or no connection.
The language is known from the spawn or attach (no wire call then); a
connection that cannot say counts as :UNKNOWN, so its code is not trusted."
  (let* ((lm:*state* (lisp-tools-state tools))
         (conn (lm::job-connection-of args))
         (language (and conn
                        (handler-case (lm::connection-language conn)
                          (repl:repl-error () :unknown)))))
    (and language (not (eq language :common-lisp)) language)))

(defun %foreign-code-resources (tools args)
  "(\"session:<language>:eval\") when the call with ARGS runs code in a session
that is not a Lisp image (\"session:python:eval\", \"session:shell:eval\",
\"session:javascript:eval\", \"session:powershell:eval\"), else NIL. The Lisp
form scanner says nothing true about such code (`rm -rf x` reads as three
symbols), so it gets one resource that no observe rule accepts: it always
asks, and :OBSERVE refuses it. 0.12.0 (#48): the session: prefix keeps it
apart from Lisp scan resources (\"lisp:calls x:eval\")."
  (alexandria:when-let ((language (%foreign-language tools args)))
    (list (format nil "session:~(~A~):eval" language))))

(defun %code-resources (tools args)
  "FORM-RESOURCES of the `code` argument, in the call's package or the
source's; (\"*\") for missing or blank code. 0.8.0: code for a session that is
not a Lisp image is not Lisp to scan: its one resource is
\"session:<language>:eval\" (%FOREIGN-CODE-RESOURCES), which is never
observe-safe."
  (let ((code (lm::arg-string args "code")))
    (cond ((%blank-p code) (list "*"))
          ((%foreign-code-resources tools args))
          (t (or (lm:form-resources code :package (or (lm::arg-string args "package")
                                                      (lisp-tools-package tools)))
                 (list "*"))))))

(defun %absolute-path-p (path)
  (or (and (plusp (length path)) (char= (char path 0) #\/))
      (and (> (length path) 1) (char= (char path 1) #\:))))

(defun %normalize-relative (path)
  "PATH's parts with . and empty parts dropped and .. applied, or NIL when it
climbs out."
  (let ((stack '()))
    (dolist (part (uiop:split-string path :separator "/") (format nil "~{~A~^/~}" (reverse stack)))
      (cond ((member part '("" ".") :test #'string=))
            ((string= part "..") (if stack (pop stack) (return nil)))
            (t (push part stack))))))

(defun %path-resource (tools path)
  "\"path:<rel>\": lexical, relative to the root, or PATH as given when it
climbs out of it (agent-tools' convention)."
  (let* ((p (substitute #\/ #\\ path))
         (root (substitute #\/ #\\ (namestring (lisp-tools-root tools))))
         (rel (cond ((not (%absolute-path-p p)) (%normalize-relative p))
                    ((and (> (length p) (length root)) (string= root p :end2 (length root)))
                     (%normalize-relative (subseq p (length root))))
                    ((string= (string-right-trim "/" p) (string-right-trim "/" root)) "")
                    (t nil))))
    (concatenate 'string "path:" (if (and rel (string/= rel "")) rel (if rel "." path)))))

(defun %compile-resources (tools args)
  "repl-compile: the file, then the scan of the located form in the package in
effect at it, or of the whole file. On a session that is not a Lisp image:
the file and \"session:<language>:eval\" (the file is that language's code)."
  (let ((path (lm::arg-string args "path"))
        (foreign (%foreign-code-resources tools args)))
    (cond ((%blank-p path) (list "*"))
          (foreign (cons (%path-resource tools path) foreign))
          (t
           (handler-case
               (let ((lm:*state* (lisp-tools-state tools)))
                 (let ((parsed (lm::read-project-file path))
                       (locator (lm::arg-string args "locator")))
                   (cons (%path-resource tools path)
                         (if (%blank-p locator)
                             (lm:form-resources (src:source-string (src:parsed-source-text parsed)))
                             (let ((node (lm::locate-in parsed locator)))
                               (lm:form-resources (src:node-text node)
                                                  :package (src:package-at parsed (src:node-start node))))))))
             ((or lm::lisp-mcp-error src:lisp-source-error) ()
               (list (concatenate 'string "path:" path) "lisp:*")))))))

(defun %edit-items (args)
  "The edit call's items (0.10.0: one edit tool, a list of ops), each a copy
with the call's path as its default path. Not a list of objects → NIL."
  (let ((edits (lm::arg args "edits"))
        (path (lm::arg-string args "path")))
    (when (and (or (vectorp edits) (listp edits)) (not (stringp edits)))
      (loop for item in (coerce edits 'list)
            when (hash-table-p item)
              collect (let ((copy (make-hash-table :test #'equal)))
                        (maphash (lambda (k v) (setf (gethash (string k) copy) v)) item)
                        (when (and path (%blank-p (lm::arg-string copy "path"))
                                   (not (string-equal (lm::arg-string copy "op" "") "rename-symbol")))
                          (setf (gethash "path" copy) path))
                        copy)))))

(defun %edit-resources (tools args)
  "Resources of an edit call: each item's path and target_path (\"*\" for an
item with none, e.g. a project-wide rename-symbol), and with compile=true each
item's code scan."
  (let ((items (%edit-items args))
        (out '()))
    (flet ((add (r) (pushnew r out :test #'string=)))
      (when (null items) (add "*"))
      (dolist (item items)
        (let ((paths (remove nil (mapcar (lambda (key)
                                           (let ((p (lm::arg-string item key)))
                                             (and (not (%blank-p p)) (%path-resource tools p))))
                                         '("path" "target_path")))))
          (mapc #'add (or paths (list "*")))))
      (when (lm::arg-bool args "compile")
        (dolist (item items)
          (mapc #'add (%edit-compile-resources tools item)))))
    (nreverse out)))

(defun %edit-compile-resources (tools args)
  "One edit item with compile=true (ARGS: its fields, path defaulted): the scan
of `code` in the package in effect where it lands (SRC:PACKAGE-AT the located
form: its start, or its end for op insert after it, the default), as the edit
compiles it and as repl-compile scans (#17). No locatable form →
%CODE-RESOURCES (the call's package or the source's)."
  (let ((code (lm::arg-string args "code"))
        (path (lm::arg-string args "path"))
        (locator (lm::arg-string args "locator")))
    (if (or (%blank-p code) (%blank-p path) (%blank-p locator))
        (%code-resources tools args)
        (or (handler-case
                (let* ((lm:*state* (lisp-tools-state tools))
                       (parsed (lm::read-project-file path))
                       (node (lm::locate-in parsed locator))
                       (after (and (string-equal (lm::arg-string args "op" "") "insert")
                                   (not (string-equal (lm::arg-string args "where" "after")
                                                      "before"))))
                       (offset (if after (src:node-end node) (src:node-start node))))
                  (or (lm:form-resources code :package (src:package-at parsed offset))
                      (list "*")))
              ((or lm::lisp-mcp-error src:lisp-source-error) () nil))
            (%code-resources tools args)))))

(defun %restart-name (name)
  "restart-info-name downcased, without a package prefix or a leading *."
  (let* ((s (string-downcase (princ-to-string name)))
         (colon (position #\: s :from-end t))
         (s (if colon (subseq s (1+ colon)) s)))
    (if (and (plusp (length s)) (char= (char s 0) #\*)) (subseq s 1) s)))

(defun %restart-resources (tools args)
  (let* ((state (lisp-tools-state tools))
         (index (lm::arg-int args "restart"))
         (conn (handler-case (lm::find-connection (lm::arg-string args "connection") state)
                 (lm::lisp-mcp-error () nil)))
         (debugger (and conn index (repl:repl-debugger-state conn)))
         (restarts (and debugger (repl:debugger-state-restarts debugger)))
         (restart (and restarts (>= index 0)
                       (or (find index restarts :key #'repl:restart-info-index)
                           (nth index restarts)))))
    (if restart
        (list (concatenate 'string "restart:" (%restart-name (repl:restart-info-name restart))))
        (list "*"))))

(defun %prefix-p (prefix name)
  (alexandria:starts-with-subseq prefix name))

(defun %resources (tools name args)
  "Resources of tool NAME with decoded ARGS (see the brief's table). A session
that is not a Lisp image (0.12.0, #47 #48): code is
\"session:<language>:eval\", a load is \"session:<language>:load:<name>\";
repl-spawn of one is \"image:spawn:<backend>\", repl-connect to one is
\"image:<backend>:<host>:<port>\" or \"image:<backend>:<url>\". A Swank or
Slynk attach stays \"image:<host>:<port>\"."
  (flet ((path-of (key)
           (let ((p (lm::arg-string args key)))
             (and (not (%blank-p p)) (%path-resource tools p)))))
    (cond ((member name '("repl-eval" "debug-eval-in-frame" "debug-return-from-frame") :test #'string=)
           (%code-resources tools args))
          ((string= name "inspect")
           (if (%blank-p (lm::arg-string args "code"))
               (let ((result (lm::arg-int args "result")))
                 (if result (list (format nil "inspect:~D" result)) (list "*")))
               (%code-resources tools args)))
          ((string= name "repl-compile") (%compile-resources tools args))
          ((string= name "edit") (%edit-resources tools args))
          ((%prefix-p "source-" name)
           (let ((p (path-of "path"))) (if p (list p) (list "*"))))
          ((member name '("repl-load-system" "repl-run-tests") :test #'string=)
           (let ((system (lm::arg-string args "system"))
                 (foreign (%foreign-language tools args)))
             (cond ((%blank-p system) (list "*"))
                   (foreign (list (format nil "session:~(~A~):load:~A" foreign system)))
                   (t (list (concatenate 'string "system:" (string-downcase system)))))))
          ((string= name "debug-invoke-restart") (%restart-resources tools args))
          ((string= name "repl-spawn")
           (let ((backend (lm::arg-string args "backend" "swank")))
             (list (if (member backend '("swank" "slynk") :test #'string-equal)
                       "image:spawn"
                       (format nil "image:spawn:~(~A~)" backend)))))
          ((string= name "repl-connect")
           (let* ((port (lm::arg-int args "port"))
                  (url (lm::arg-string args "url"))
                  (backend (lm::arg-string args "backend" "swank"))
                  ;; #47: an attach to a session that is not Lisp names its backend
                  (prefix (if (member backend '("swank" "slynk") :test #'string-equal)
                              "image:"
                              (format nil "image:~(~A~):" backend))))
             (cond (port (list (format nil "~A~A:~D" prefix (lm::arg-string args "host" "127.0.0.1") port)))
                   ((not (%blank-p url)) (list (concatenate 'string prefix url)))
                   (t (list "*")))))
          (t (list "*")))))

(defun observe-safe-resources-p (resources &optional allow)
  "True when every one of RESOURCES is \"lisp:pure\", matches \"lisp:reads *\",
or matches one of the globs ALLOW (ai-agent-protocol glob syntax)."
  (every (lambda (r)
           (or (string= r "lisp:pure")
               (agent:permission-glob-match-p "lisp:reads *" r)
               (some (lambda (glob) (agent:permission-glob-match-p glob r)) allow)))
         resources))

;;; Observe mode

(defparameter +observe-feedback+
  "This source is in observe mode: it runs only read tools and code that scans to lisp:pure or lisp:reads (plus the source's observe-allow globs). Inspect the image without changing it; ask the user to run anything else."
  "Feedback of an OBSERVE-MODE-REFUSED.")

(defun %permission-policy (allow)
  "#160: one policy over a call's facts decides allow / ask / refuse. Last
match wins per resource, the strictest over the resources, default permit.
Actions are tool names; resources the call's code scan (code tools, edit with
compile=true) or \"*\"; context facts: (needs-approval) when asking whether to
ask, (mode observe) for the observe gate and tool list, (read-kind) for a
read tool, (code) when a scan is judged, (bad-arguments) when a code tool's
arguments do not parse. ALLOW: the source's observe-allow globs."
  (stack-policy:parse-policy
   `(defpolicy "lisp-tools" (:combining :last-match :default :permit)
      ;; observe mode offers read tools and +OBSERVE-TOOLS+ only
      (forbid :id "observe-write-tool" :when (and (mode observe) (not (read-kind)))
              :feedback ,+observe-feedback+)
      ,@(loop for name in +observe-tools+
              collect `(permit :id ,(format nil "observe-tool-~A" name) :action ,name :when (mode observe)))
      ;; with :needs-approval: code asks unless its scan is safe, edits that
      ;; compile likewise, +APPROVAL-TOOLS+ always
      ,@(loop for name in +code-tools+
              collect `(ask :id ,(format nil "code-~A" name) :action ,name :when (and (needs-approval) (code))))
      (ask :id "edit-compile" :action "edit" :when (and (needs-approval) (code)))
      ,@(loop for name in +approval-tools+
              collect `(ask :id ,(format nil "approval-~A" name) :action ,name :when (needs-approval)))
      ;; observe mode refuses code whose scan is not safe
      ,@(loop for name in +code-tools+
              collect `(forbid :id ,(format nil "observe-code-~A" name) :action ,name
                               :when (and (mode observe) (code)) :feedback ,+observe-feedback+))
      ;; safe scan resources: lisp:pure, lisp:reads *, the observe-allow globs
      ,@(loop for name in (append +code-tools+ '("edit"))
              nconc (loop for pattern in (list* "lisp:pure" "lisp:reads *" allow)
                          for i from 0
                          collect `(permit :id ,(format nil "safe-~A-~D" name i) :action ,name
                                           :resource ,pattern :when (code))))
      (ask :id "arguments-unreadable" :when (and (needs-approval) (bad-arguments))))))

(defun %permission-context (tools name args &key approval observe)
  "The request facts of tool NAME's call with decoded ARGS (NIL when they do
not parse) → (values resources facts). APPROVAL: is the call asked about;
OBSERVE: the observe gate (only an :OBSERVE source)."
  (let ((facts '()) (resources '()))
    (when approval (push '(needs-approval) facts))
    (when (and observe (eq (lisp-tools-mode tools) :observe)) (push '(mode observe) facts))
    (when (%read-kind-p name) (push '(read-kind) facts))
    (cond ((member name +code-tools+ :test #'string=)
           (cond ((null args) (push '(bad-arguments) facts))
                 ((and (string= name "inspect") (%blank-p (lm::arg-string args "code"))))
                 (t (setf resources (%code-resources tools args)))))
          ((and (string= name "edit") args (lm::arg-bool args "compile"))
           (let ((items (%edit-items args)))
             (if items
                 (setf resources (loop for item in items append (%edit-compile-resources tools item)))
                 (push '(bad-arguments) facts)))))
    (when resources (push '(code) facts))
    (values resources facts)))

(defun %permission-decision (tools name args &rest keys &key approval observe)
  "The policy's decision on tool NAME's call with ARGS (see
%PERMISSION-CONTEXT) → (values decision resources facts)."
  (declare (ignore approval observe))
  (multiple-value-bind (resources facts) (apply #'%permission-context tools name args keys)
    (values (stack-policy:evaluate-policy (lisp-tools-policy tools)
                                          (list :action name :resources (or resources '("*")) :context facts))
            resources facts)))

(defun %read-kind-p (name)
  "Tool NAME is read kind (lisp-mcp's readOnlyHint)."
  (and (lm::tool-def-annotations (%entry name)) t))

(defun %observe-decision (policy name)
  "POLICY's decision on offering tool NAME in :OBSERVE mode."
  (stack-policy:evaluate-policy policy (list :action name :resources '("*")
                                             :context `((mode observe) ,@(and (%read-kind-p name) '((read-kind)))))))

(defun %observe-offers-p (policy name)
  "An :OBSERVE source offers tool NAME: POLICY does not forbid it."
  (not (eq :forbid (stack-policy:decision-effect (%observe-decision policy name)))))

(defun %refuse (name resources decision)
  "Signal OBSERVE-MODE-REFUSED for tool NAME with the offending RESOURCES;
its feedback and text come from the policy DECISION."
  (let ((explanation (stack-policy:policy-explain decision)))
    (error 'observe-mode-refused
           :action name
           :resources resources
           :call-resources resources
           :feedback (or (stack-policy:decision-feedback decision) +observe-feedback+)
           :explanation explanation
           :message (format nil "~A is refused in observe mode~@[ (~{~A~^, ~})~]~%~A"
                            name resources explanation))))

(defun %observe-refused-tool-p (tools name)
  "NAME is a tool of the source's full catalog that :OBSERVE mode leaves out."
  (and (eq (lisp-tools-mode tools) :observe)
       (not (%offered-p tools name))
       (member name (%catalog (lisp-tools-state tools)) :test #'equal)
       t))

(defun %observe-gate (tools name args)
  "In :OBSERVE mode, refuse a call the permission policy forbids (code whose
scan is not observe-safe), with only the offending resources. Runs before the
handler."
  (when (eq (lisp-tools-mode tools) :observe)
    (multiple-value-bind (decision resources facts) (%permission-decision tools name args :observe t)
      (when (eq (stack-policy:decision-effect decision) :forbid)
        (%refuse name
                 (remove-if-not (lambda (r)
                                  (eq :forbid (stack-policy:decision-effect
                                               (stack-policy:evaluate-policy
                                                (lisp-tools-policy tools)
                                                (list :action name :resources (list r) :context facts)))))
                                resources)
                 decision)))))

;;; Calls

(defun %safe-resources (tools name arguments)
  "TOOL-PERMISSION-RESOURCES' value: never signals."
  ;; Rules must not crash a run: arguments that do not parse, or a failed
  ;; lookup, give the catch-all resource.
  (handler-case (%resources tools name (%decode-arguments arguments))
    (error () (list "*"))))

;;; #22: Swank and Slynk hand the debugger of a thread no request runs in to
;;; their default connection, the newest one. An observer attached to an
;;; image would take those debuggers from the owner's connection (and strand
;;; them when it closes), so an :OBSERVE attach moves its own connection to
;;; the end of the image's connection list: the owner stays the default.

(defparameter +keep-owner-default-form+
  "(ignore-errors
 (dolist (name '(\"SWANK\" \"SLYNK\"))
  (let* ((p (find-package name))
         (conn-var (and p (find-symbol \"*EMACS-CONNECTION*\" p)))
         (list-var (and p (find-symbol \"*CONNECTIONS*\" p)))
         (conn (and conn-var (boundp conn-var) (symbol-value conn-var))))
    (when (and conn list-var)
      (let* ((lock-var (find-symbol \"*CONNECTION-LOCK*\" p))
             (with-lock (find-symbol \"CALL-WITH-LOCK-HELD\" p))
             (demote (lambda ()
                       (let ((all (symbol-value list-var)))
                         (when (and (member conn all) (rest all))
                           (setf (symbol-value list-var)
                                 (append (remove conn all) (list conn))))))))
        (if (and lock-var (boundp lock-var) with-lock (fboundp with-lock))
            (funcall with-lock (symbol-value lock-var) demote)
            (funcall demote)))))))"
  "Image code an :OBSERVE attach runs on its new connection (#22).")

(defun %keep-owner-default (tools)
  "After an :OBSERVE repl-connect: make the new (default) connection, when it
is a Lisp image, stop being the image's default for unowned debuggers."
  (let* ((state (lisp-tools-state tools))
         (conn (let ((name (bt2:with-lock-held ((lm::state-lock state))
                             (lm::state-default-connection state))))
                 (and name (lm::connection-named name :state state)))))
    (when (and conn (lm::lisp-connection-p conn :state state))
      (handler-case (repl:repl-eval conn +keep-owner-default-form+ :package "CL-USER")
        (error (e) (warn "lisp-tools: could not keep the image owner's default connection: ~A" e))))))

(defun call-lisp-tool (tools name arguments)
  "Run tool NAME with ARGUMENTS (a JSON object string or a string-keyed hash
table) synchronously → its result string. Any call after CLOSE-LISP-TOOLS →
TOOL-UNAVAILABLE; a name not offered → AGENT-UNKNOWN-TOOL (in :OBSERVE mode a
tool of the full catalog → OBSERVE-MODE-REFUSED); code an observe source does
not run → OBSERVE-MODE-REFUSED, before the handler; arguments that are not a
JSON object, and lisp-mcp's argument / path / locator / edit / no-connection
/ unknown-connection errors → TOOL-INPUT-ERROR (message kept). Other
conditions (wire errors) pass through."
  (when (lisp-tools-closed-p tools)
    (error 'agent:tool-unavailable
           :message (format nil "~A: this lisp-tools source is closed" name)))
  (let ((state (lisp-tools-state tools)))
    (unless (%offered-p tools name)
      (if (%observe-refused-tool-p tools name)
          (%refuse name (%safe-resources tools name arguments)
                   (%observe-decision (lisp-tools-policy tools) name))
          (error 'agent:agent-unknown-tool
                 :name name
                 :message (format nil "lisp-tools offers no tool ~S" name))))
    (let ((args (%decode-arguments arguments)))
      (%observe-gate tools name args)
      (let* ((wrapped (lm::served-handler (%entry name))))
        (handler-case (let ((lm:*state* state)
                            (lm::*server* nil))
                        (prog1 (funcall wrapped args)
                          (when (and (equal name "repl-connect") (eq (lisp-tools-mode tools) :observe))
                            (%keep-owner-default tools))))
          ((or lm::lisp-mcp-error src:lisp-source-error) (c)
            (error 'agent:tool-input-error :message (princ-to-string c))))))))

(defun close-lisp-tools (tools)
  "Disconnect every connection (killing spawned images and waiting, at most
LISP-MCP::*IMAGE-EXIT-TIMEOUT* seconds each, for them to exit; attached ones
keep running), interrupt running jobs, and refuse later calls. Idempotent.
→ NIL"
  (let ((state (lisp-tools-state tools))
        (connections '())
        (jobs '()))
    (bt2:with-lock-held ((lm::state-lock state))
      (when (%closed tools) (return-from close-lisp-tools nil))
      ;; H4b: the queue goes, and no event is made after this (the hooks
      ;; are off, and every producer re-checks CLOSED under this lock)
      (setf (%closed tools) t
            (%events tools) '()
            (lm::state-connection-hook state) nil
            (lm::state-job-hook state) nil
            connections (loop for entry being the hash-values of (lm::state-entries state)
                              collect (cons (lm::entry-name entry) (lm::entry-connection entry)))
            jobs (remove-if-not #'lm::job-running-p (lm::state-jobs state))))
    ;; One dead wire must not keep the other images alive: a REPL-ERROR on
    ;; one connection is dropped and the rest are still closed.
    (dolist (job jobs)
      (when (lm::job-connection job)
        (handler-case (repl:repl-interrupt (lm::job-connection job)
                                           :thread (lm::job-interrupt-thread job))
          (repl:repl-error () nil))))
    (loop for (name . conn) in connections
          do (handler-case (lm::disconnect-connection conn :kill t) ; kills only spawned images
               (repl:repl-error () nil))
             (lm::remove-connection name :state state))
    nil))

(defun lisp-tools-connection-info (tools &optional connection)
  "#46: what connection CONNECTION of TOOLS (a name; default: the source's
default connection) says about itself, a plist: :NAME, :LANGUAGE (a keyword:
:COMMON-LISP, :PYTHON, :JAVASCRIPT, :SHELL, :POWERSHELL; :UNKNOWN when it
does not say), :IMPLEMENTATION, :VERSION, :PID, :CONTEXT (as
REPL-PROTOCOL:CONNECTION-INFO gives them), :CAPABILITIES (the keywords of
REPL-PROTOCOL:REPL-CAPABILITIES) and :SPAWNED (true for a session this source
started). NIL when there is no such connection. A closed connection is
(:NAME N :CLOSED T); a stopped image (a job-control stop) is (:NAME N
:SPAWNED T :STOPPED T), without a call into it. Otherwise this is a call into
the session: a failure signals REPL-PROTOCOL:REPL-ERROR."
  (let* ((lm:*state* (lisp-tools-state tools))
         (conn (handler-case (lm::find-connection connection lm:*state*)
                 (lm::lisp-mcp-error () nil)))
         (name (and conn (lm::registered-name conn))))
    (when conn
      (let ((process (repl:connection-process conn)))
        (cond ((not (repl:repl-connected-p conn)) (list :name name :closed t))
              ((lm::process-stopped-p process) (list :name name :spawned t :stopped t))
              (t (let* ((info (repl:repl-connection-info conn))
                        (language (or (repl:connection-info-language info) :unknown)))
                   (when name
                     (lm::note-connection-language name language))
                   (list :name name
                         :language language
                         :implementation (repl:connection-info-implementation info)
                         :version (repl:connection-info-version info)
                         :pid (repl:connection-info-pid info)
                         :context (repl:connection-info-context info)
                         :capabilities (repl:repl-capabilities conn)
                         :spawned (and process t)))))))))

(defun lisp-tools-instructions (tools)
  "Text for the agent's instructions: lisp-mcp's server instructions for the
source's groups, without the MCP resources line; :OBSERVE adds a line that
starts with \"OBSERVE MODE\"."
  (let* ((text (lm::server-instructions :state (lisp-tools-state tools)))
         (lines (remove-if (lambda (line) (alexandria:starts-with-subseq "Resources:" line))
                           (uiop:split-string text :separator '(#\Newline)))))
    (format nil "~{~A~^~%~}~@[~%~A~]~@[~%~A~]" lines
            (and (lisp-tools-image-events-p tools)
                 (lm::image-tools-p :state (lisp-tools-state tools))
                 (if (eq (lisp-tools-mode tools) :observe)
                     "IMAGE EVENTS: a user turn that starts with <lisp-image-event> reports what an image did outside a tool call (a thread entered the debugger, or a detached job jN ended); look with debug-state, debug-backtrace or job-status and tell the user which restart you would choose."
                     "IMAGE EVENTS: a user turn that starts with <lisp-image-event> reports what an image did outside a tool call (a thread entered the debugger, or a detached job jN ended); answer it with the debug tools (debug-invoke-restart with its connection) or job-status."))
            (and (eq (lisp-tools-mode tools) :observe)
                 "OBSERVE MODE: only read tools and repl-eval / debug-eval-in-frame / inspect code that scans to lisp:pure or lisp:reads run (repl-connect attaches; no spawn, edit, compile, load or restart). Anything else is refused as a tool result."))))

;;; ai-agent-protocol tool source

(defun %copy-schema (schema)
  "SCHEMA with fresh top-level and properties tables: TOOL-SCHEMA adds
arguments in place, and the registry's schema must stay as it is."
  (let ((copy (alexandria:copy-hash-table schema)))
    (alexandria:when-let ((props (gethash "properties" copy)))
      (setf (gethash "properties" copy) (alexandria:copy-hash-table props)))
    copy))

(defmethod agent:list-agent-tools ((source lisp-tools) &key context)
  "→ LLM-TOOL descriptors with lisp-mcp's names, descriptions and schemas (as
its server offers them for the source's groups), in catalog order. 0.14.0
(#43): only the tools lisp-mcp's tools/list would show now (the source's
:TOOL-LIST mode; by default those a live connection can run, and those that
need none). The others can still be called."
  (declare (ignore context))
  (let* ((lm:*state* (lisp-tools-state source))
         (visible (lm::visible-tool-names)))
    (loop for name in (lisp-tools-names source)
          for entry = (%entry name)
          when (member name visible :test #'string=)
            collect (llm:make-llm-tool :name name
                                       :description (lm::tool-def-description entry)
                                       :parameters (lm::tool-schema name (%copy-schema (lm::tool-def-schema entry)))))))

(defmethod agent:tool-executable-p ((source lisp-tools) name &key context)
  (declare (ignore context))
  (%offered-p source name))

(defun %needs-approval-p (source name arguments)
  "The permission policy asks about tool NAME's call with ARGUMENTS."
  (let ((args (handler-case (%decode-arguments arguments)
                (agent:tool-input-error () nil))))
    (eq :ask (stack-policy:decision-effect (%permission-decision source name args :approval t)))))

(defmethod agent:tool-needs-approval-p ((source lisp-tools) name arguments &key context)
  "With :NEEDS-APPROVAL true: code tools (and edits with compile=true) ask
unless their scan is observe-safe; +APPROVAL-TOOLS+ always ask; the rest never."
  (declare (ignore context))
  (and (lisp-tools-needs-approval source)
       (%needs-approval-p source name arguments)))

(defmethod agent:invoke-tool-async ((source lisp-tools) name arguments
                                    &key context callback error-callback)
  "CALL-LISP-TOOL off the event loop; the result string goes to CALLBACK, a
signalled condition to ERROR-CALLBACK."
  (if (or (%offered-p source name) (%observe-refused-tool-p source name))
      ;; The protocol's sync function-tool path: a worker thread, then the
      ;; value or the condition delivered on the loop.
      (agent:invoke-tool-async
       (agent:make-function-tool
        :name name
        :handler (lambda (args) (call-lisp-tool source name args)))
       name arguments
       :context context :callback callback :error-callback error-callback)
      (call-next-method)))

(defmethod agent:tool-permission-resources ((source lisp-tools) name arguments &key context)
  "Resources of the call (see the H4a brief): code scans, path:, system:,
restart:, image:, inspect:; (\"*\") when the arguments do not parse."
  (declare (ignore context))
  (%safe-resources source name arguments))
