(in-package #:lisp-mcp)

;;; 0.25.0 (#148): the ui tools, the MCP side of ui-protocol's agent access.
;;; ui-protocol runs in the connected image, not here: lisp-mcp has no
;;; dependency on it. Each call sends one self-contained form (UI-FORM) with
;;; REPL:REPL-EVAL. The form reads in any image (only CL symbols, uninterned
;;; variables and literals), looks for ui-protocol's agent access, and only
;;; then reads the text of src/ui-image.lisp, which names ui-protocol's
;;; exported symbols. The image answers with one printed datum; UI-REQUEST
;;; reads it with REPL:READ-WIRE-FORM (no READ, nothing interned) and turns
;;; the refusals into conditions, whose reports are the tool error texts.
;;; Nothing is defined in the image and nothing a client sends is evaluated
;;; there: it travels as literals written by REPL:WIRE-FORM-STRING.

(defmacro ui-image-source ()
  "The text of src/ui-image.lisp when this file is compiled, without its
comment lines and indentation (it has no string that spans lines), as a
literal (the executable is a dumped image: no file lookup at run time)."
  (with-output-to-string (s)
    (dolist (line (uiop:read-file-lines
                   (asdf:system-relative-pathname "lisp-mcp" "src/ui-image.lisp")))
      (let ((text (string-left-trim " " line)))
        (unless (or (string= text "") (char= (char text 0) #\;))
          (write-line text s))))))

(defparameter *ui-image-source* (ui-image-source)
  "The image side of the ui tools: the text of one LAMBDA form (see src/ui-image.lisp).")

(defparameter *ui-agent-access-symbols*
  '("UI-RUNS" "UI-TREE" "UI-TREE-TEXT" "UI-FIND" "UI-ACT" "UI-WAIT-FOR" "UI-WATCH")
  "Names STACK-UI exports from ui-protocol 0.3.0 on (its agent access): an
image that has them all can run the ui tools.")

(defparameter *ui-actions*
  '("click" "change" "toggle" "select" "sort" "page" "activate" "submit"
    "choose" "cancel" "dismiss" "close" "focus")
  "The `action` values of ui-act: ui-protocol's actions.")

(defvar *ui-call-timeout* 30
  "Seconds a ui call may take in the image (ui-wait: its timeout on top).")

(defvar *ui-watch-seconds* 10
  "Seconds one long poll of a lisp-ui:// watcher waits in the image for a
commit. An unsubscribed watcher ends, and its ui-watch with it, within that.")

;;; Conditions: what a ui tool answers as a tool error.

(define-condition ui-tool-error (lisp-mcp-error) ()
  (:documentation "A ui tool could not do what was asked."))

(define-condition ui-protocol-missing (ui-tool-error)
  ((connection :initarg :connection :reader ui-error-connection))
  (:report (lambda (c s)
             (format s "~A has no ui-protocol 0.3.0 or newer loaded (its agent access): load ui-protocol in the image, e.g. with repl-load-system, then call again"
                     (ui-error-connection c)))))

(define-condition ui-run-unknown (ui-tool-error)
  ((name :initarg :name :reader ui-error-run-name
         :documentation "The run asked for, or NIL when none was named.")
   (live :initarg :live :reader ui-error-live-runs))
  (:report (lambda (c s)
             (let ((name (ui-error-run-name c))
                   (live (ui-error-live-runs c)))
               (cond ((null live)
                      (format s "No live UI runs~@[ (asked for ~A)~]" name))
                     (name
                      (format s "No live UI run named ~A. Live runs: ~{~A~^, ~}" name live))
                     (t
                      (format s "Which run? Pass run: one of ~{~A~^, ~}" live)))))))

(define-condition ui-thread-ended (ui-tool-error)
  ((run :initarg :run :reader ui-error-run))
  (:report (lambda (c s)
             (format s "The UI thread of run ~A has ended, so nothing steps the run and it cannot answer. Start it on a thread that keeps stepping it"
                     (ui-error-run c)))))

(define-condition ui-not-actionable (ui-tool-error)
  ((action :initarg :action :reader ui-error-action)
   (path :initarg :path :reader ui-error-path)
   (run :initarg :run :reader ui-error-run)
   (reason :initarg :reason :reader ui-error-reason
           :documentation "ui-protocol's reason word: missing, hidden, disabled, no-handler, denied, unsupported.")
   (explanation :initarg :explanation :initform nil :reader ui-error-explanation
                :documentation "What policy-explain says about a denial, or NIL."))
  (:report (lambda (c s)
             (format s "Not actionable: ~A ~A in ~A: ~A~@[~%~A~]"
                     (ui-error-action c) (ui-path-json (ui-error-path c)) (ui-error-run c)
                     (ui-error-reason c) (ui-error-explanation c))))
  (:documentation "ui-protocol's UI-NOT-ACTIONABLE, as the image reported it."))

(define-condition ui-wait-timed-out (ui-tool-error)
  ((seconds :initarg :seconds :reader ui-error-seconds)
   (criteria :initarg :criteria :reader ui-error-criteria
             :documentation "What was waited for, in words.")
   (run :initarg :run :initform nil :reader ui-error-run))
  (:report (lambda (c s)
             (format s "ui-wait timed out after ~A s: no node with ~A~@[ in ~A~]"
                     (ui-error-seconds c) (ui-error-criteria c) (ui-error-run c)))))

(define-condition ui-approval-error (ui-tool-error)
  ((caller :initarg :caller :reader ui-error-caller)
   (action :initarg :action :reader ui-error-action)
   (path :initarg :path :reader ui-error-path)
   (run :initarg :run :reader ui-error-run))
  (:documentation "The run's policy asks before the action, and it was not approved."))

(define-condition ui-approval-unavailable (ui-approval-error) ()
  (:report (lambda (c s)
             (format s "~A ~A in ~A needs approval, and nobody could be asked: this session's protocol version has no input requests. Nothing was done"
                     (ui-error-action c) (ui-path-json (ui-error-path c)) (ui-error-run c)))))

(define-condition ui-approval-declined (ui-approval-error) ()
  (:report (lambda (c s)
             (format s "~A ~A in ~A was declined by the person asked. Nothing was done"
                     (ui-error-action c) (ui-path-json (ui-error-path c)) (ui-error-run c)))))

(define-condition ui-image-error (ui-tool-error)
  ((message :initarg :message :reader ui-error-message))
  (:report (lambda (c s) (write-string (ui-error-message c) s)))
  (:documentation "The image answered a ui call with an error of its own, or with something that is no answer."))

;;; The wire

(defun ui-path-json (path)
  "PATH (a list of strings and integers) as the tools take and print it: a compact JSON array."
  (json-protocol:encode (coerce path 'vector)))

(defun ui-literal (value)
  "Lisp text for VALUE (a string, a number, T, NIL, a keyword of ours, or a
list of those) that evaluates to it in the image."
  (cond ((eq value t) "cl:t")
        ((null value) "cl:nil")
        ((consp value) (format nil "(cl:quote ~A)" (repl:wire-form-string value)))
        (t (repl:wire-form-string value))))

(defun ui-guarded-form (body)
  "Text of a form any Lisp image reads (CL symbols, uninterned variables and
literals only): BODY's value where STACK-UI exports ui-protocol's agent
access, else \"(:no-ui)\"; an error on the way gives a printed (:error text),
never the debugger. BODY may use the reader labels 1 to 8."
  (format nil "(cl:handler-case ~
(cl:if (cl:and (cl:find-package \"STACK-UI\")~{ (cl:eq :external (cl:nth-value 1 (cl:find-symbol ~S \"STACK-UI\")))~}) ~
~A ~
\"(:no-ui)\") ~
(cl:error (#9=#:c) (cl:with-standard-io-syntax (cl:let ((cl:*print-readably* cl:nil)) ~
(cl:prin1-to-string (cl:list :error (cl:princ-to-string #9#)))))))"
          *ui-agent-access-symbols* body))

(defun ui-form (op agent run keys)
  "The form one ui call evaluates: OP (a keyword of src/ui-image.lisp) for
caller AGENT on run RUN (a name or NIL) with KEYS, a plist. Its value is a
string: the printed answer (see UI-GUARDED-FORM). The image reads the text
of src/ui-image.lisp in a fresh package that is deleted at once, so no
symbol of it stays interned."
  (ui-guarded-form
   (format nil "(cl:let ((#1=#:p (cl:make-package ~S :use (cl:list \"COMMON-LISP\")))) ~
(cl:funcall (cl:unwind-protect ~
(cl:eval (cl:with-standard-io-syntax (cl:let ((cl:*package* #1#)) (cl:read-from-string ~A)))) ~
(cl:delete-package #1#))~{ ~A~}))"
           (format nil "LISP-MCP-UI-~36R" (random (expt 36 12)))
           (repl:wire-form-string *ui-image-source*)
           (mapcar #'ui-literal (list* op agent run keys)))))

(defun ui-eval (conn form &key (timeout *ui-call-timeout*))
  "Evaluate FORM (see UI-FORM) on CONN. → the datum it printed, read without
evaluation."
  (let ((result (repl:repl-eval conn form :timeout timeout :package "COMMON-LISP-USER")))
    (if (typep result 'repl:debugger-state)
        ;; the form handles every ERROR, so this is a BREAK or the like
        (error 'ui-image-error
               :message (format nil "The image entered the debugger during a ui call:~%~A"
                                (render-debugger result)))
        (let ((value (first (repl:eval-result-values result))))
          (handler-case
              (let ((text (and (stringp value) (repl:read-wire-form value))))
                (unless (stringp text)
                  (error 'ui-image-error
                         :message (format nil "The image answered a ui call with ~S" value)))
                (repl:read-wire-form text))
            (repl:repl-protocol-error (e)
              (error 'ui-image-error
                     :message (format nil "The image's answer to a ui call does not read: ~A" e))))))))

(defun ui-caller ()
  "The caller ui-protocol sees (STACK-UI:*UI-AGENT*): the MCP client's name
from its initialize, or lisp-mcp."
  (or (space-client-name (current-space)) "lisp-mcp"))

(defun ui-request (conn name op &key run keys (timeout *ui-call-timeout*))
  "Do OP (see src/ui-image.lisp) in the image of connection NAME (CONN).
→ the answer when it is (:ok …), (:ask run) or (:timeout); every other one
is signalled: UI-PROTOCOL-MISSING, UI-RUN-UNKNOWN, UI-THREAD-ENDED,
UI-NOT-ACTIONABLE, BAD-ARGUMENT (a class or role the image does not have),
UI-IMAGE-ERROR."
  (let ((answer (ui-eval conn (ui-form op (ui-caller) run keys) :timeout timeout)))
    (case (and (consp answer) (first answer))
      ((:ok :ask :timeout) answer)
      (:no-ui
       ;; whatever the last probe said
       (note-image-features name '())
       (error 'ui-protocol-missing :connection name))
      (:which-run
       (error 'ui-run-unknown :name (second answer) :live (third answer)))
      (:dead-thread
       (error 'ui-thread-ended :run (second answer)))
      (:not-actionable
       (destructuring-bind (action path run reason explanation) (rest answer)
         (error 'ui-not-actionable :action action :path path :run run :reason reason
                                   :explanation explanation)))
      (:unknown-class
       (bad-argument "No class named ~A in the image (a name in stack-ui, or package:name)"
                     (second answer)))
      (:unknown-role
       (bad-argument "No role named ~A in the image (a role's name, such as button)"
                     (second answer)))
      (:error
       (error 'ui-image-error :message (princ-to-string (second answer))))
      (t
       (error 'ui-image-error
              :message (format nil "The image answered a ui call with ~S" answer))))))

;;; Is ui-protocol there? The visibility facts of a connection's image.

(defun ui-probe-form ()
  "A small form for any Lisp image: \"(:no-ui)\" without ui-protocol's agent
access, else \"(:ok (feature …))\" with the image features the ui tools need
(their :image-needs) that the image has now: :ui-protocol, and :ui-capture
while a live run's backend has the :capture capability. It calls the exported
functions by name and waits for no UI thread."
  (ui-guarded-form
   (format nil
           "(cl:if (cl:some (cl:lambda (#1=#:row) ~
(cl:let ((#2=#:run (cl:funcall (cl:find-symbol \"FIND-UI-RUN\" \"STACK-UI\") (cl:getf #1# :name)))) ~
(cl:and #2# (cl:getf (cl:funcall (cl:find-symbol \"BACKEND-CAPABILITIES\" \"STACK-UI\") ~
(cl:funcall (cl:find-symbol \"UI-RUN-BACKEND\" \"STACK-UI\") #2#)) :capture)))) ~
(cl:funcall (cl:find-symbol \"UI-RUNS\" \"STACK-UI\"))) ~
\"(:ok (:ui-protocol :ui-capture))\" \"(:ok (:ui-protocol))\")")))

(defun probe-ui (name &key (state *state*))
  "Ask the image of connection NAME whether it has ui-protocol's agent access
and a run that can capture, and make that its IMAGE-HAS facts
(NOTE-IMAGE-FEATURES; the client hears of a change in the listed tools).
Only a live Common Lisp image that evaluates is asked. One that does not
answer keeps its facts: the next call on it says what is wrong."
  (let ((conn (and name
                   (bt2:with-lock-held ((state-lock state))
                     (alexandria:when-let ((entry (gethash name (state-entries state))))
                       (and (not (entry-dead entry)) (entry-connection entry)))))))
    (when (and conn
               (repl:repl-connected-p conn)
               (member :eval (repl:repl-capabilities conn))
               (lisp-connection-p conn :state state))
      (handler-case
          (let ((answer (ui-eval conn (ui-probe-form))))
            (note-image-features name (and (consp answer) (eq (first answer) :ok) (second answer))
                                 :state state))
        (repl:repl-error ())
        (ui-image-error ())))))

(defparameter *ui-probe-tools*
  '("repl-spawn" "repl-connect" "repl-load-system" "repl-eval" "repl-compile" "repl-run-tests")
  "Tools after which the connection's image is asked again (PROBE-UI): it is
new, or code that ran in it may have loaded ui-protocol or started a run.")

(defun ui-probing-handler (name handler)
  "HANDLER for tool NAME; for one of *UI-PROBE-TOOLS* on a server with the ui
group, the image of the call's connection is probed after a normal return.
It wraps the whole call (the job handler too), so it runs in the request's
thread, where a change of the tool list is told."
  (if (and (group-on-p :ui) (member name *ui-probe-tools* :test #'string=))
      (lambda (args)
        (multiple-value-prog1 (funcall handler args)
          (probe-ui (connection-argument-name args))))
      handler))

;;; Arguments

(defparameter +ui-run+ '("run" "string" nil))
(defparameter +ui-path+ '("path" "array" nil))
(defparameter +ui-criteria+
  '(("role" "string" nil)
    ("name" "string" "Exact")
    ("contains" "string" "Part of the name")
    ("class" "string" nil)
    ("within" "array" "A path")))

(defun ui-connection (args tool)
  "→ (values connection name) for the ui tool TOOL called with ARGS: a Common Lisp image."
  (let ((conn (conn args)))
    (require-lisp-connection conn tool "calls ui-protocol in the image")
    (values conn (or (registered-name conn) "The image"))))

(defun ui-path-argument (args name)
  "The key path in argument NAME of ARGS as a list of strings and integers; NIL when absent."
  (let ((value (arg args name)))
    (cond ((null value) nil)
          ((and (typep value 'sequence) (not (stringp value))
                (every (lambda (key) (or (stringp key) (integerp key))) value))
           (coerce value 'list))
          (t (bad-argument "~A must be a path: a JSON array of keys (strings or integers), as ui-find prints it, e.g. [\"main\",\"items\",2]"
                           name)))))

(defun ui-value-argument (args)
  "The `value` of ui-act. → (values value present-p): a string, a number, T or
NIL (true / false), or a list of strings."
  (let ((value (arg args "value" :absent)))
    (cond ((eq value :absent) (values nil nil))
          ((or (stringp value) (integerp value)) (values value t))
          ((realp value) (values (float value 1d0) t))
          ((member value '(t :true)) (values t t))
          ((member value '(nil :false :json-false)) (values nil t))
          ((and (typep value 'sequence) (every #'stringp value)) (values (coerce value 'list) t))
          (t (bad-argument "value must be a string, a number, true / false, or an array of strings")))))

(defun ui-action-argument (args)
  "The `action` of ui-act as ui-protocol's keyword; anything but one of *UI-ACTIONS* is refused here."
  (let ((action (find (require-arg args "action") *ui-actions* :test #'string-equal)))
    (unless action
      (bad-argument "Unknown action ~A; use one of ~{~A~^, ~}" (arg-string args "action") *ui-actions*))
    (values (intern (string-upcase action) :keyword) action)))

(defun ui-criteria-keys (args)
  "The ui-find criteria of ARGS as keys of the image call."
  (list :role (arg-string args "role") :name (arg-string args "name")
        :contains (arg-string args "contains") :class (arg-string args "class")
        :within (ui-path-argument args "within")))

(defun ui-criteria-words (args)
  "The criteria of ARGS in words, for the timeout error."
  (let ((parts (loop for name in '("role" "name" "contains" "class")
                     for value = (arg-string args name)
                     when value collect (format nil "~A ~S" name value))))
    (alexandria:when-let ((within (ui-path-argument args "within")))
      (setf parts (append parts (list (format nil "within ~A" (ui-path-json within))))))
    (format nil "~:[any criteria~;~:*~{~A~^, ~}~]" parts)))

(defun render-ui-matches (rows)
  "ROWS, ((path line) …), one per line: the path as JSON, then role, name and flags."
  (if rows
      (with-text (s)
        (loop for (path line) in rows
              do (format s "~A  ~A~%" (ui-path-json path) line)))
      (format nil "No match~%")))

;;; Approval: the run's policy asks, the person decides.

(defun ui-session-can-be-asked-p ()
  "True when the current session's protocol version has input requests (it
is newer than the last handshake-based revision)."
  (and *server*
       (string> (mcp:mcp-session-protocol-version *server*) mcp:+mcp-legacy-protocol-version+)
       t))

(defun ui-approved-p (caller action path run)
  "Ask the person, through an MCP input request with id approve, whether
CALLER may do ACTION on PATH in RUN. The first time this signals
MCP:MCP-INPUT-REQUIRED (the tools/call result is input_required); when the
client calls again with the response, → true for accept. A session that
cannot be asked signals UI-APPROVAL-UNAVAILABLE."
  (unless (ui-session-can-be-asked-p)
    (error 'ui-approval-unavailable :caller caller :action action :path path :run run))
  (let ((response (mcp:request-elicitation
                   (mcp:json-object
                    "message" (format nil "~A wants to ~A ~A in the UI run ~A, and the run's policy asks first. Allow it?"
                                      caller action (ui-path-json path) run)
                    "requestedSchema" (mcp:json-object "type" "object" "properties" (mcp:json-object)))
                   :id "approve")))
    (and (hash-table-p response) (equal "accept" (gethash "action" response)))))

;;; Tools

(define-tool "ui-list"
    (args :description "Live ui-protocol runs in the image: name, title, backend, state, access."
          :needs (repl:repl-eval) :lisp-only t :group :ui :image-needs (:ui-protocol))
    (input-schema +connection+)
  (multiple-value-bind (conn name) (ui-connection args "ui-list")
    (let ((rows (second (ui-request conn name :list))))
      ;; a run that can capture may have come or gone
      (probe-ui name)
      (if rows
          (with-text (s)
            (loop for (run title backend state access) in rows
                  do (format s "~A  ~S  ~A  ~A  ~A~%" run title backend state access)))
          (format nil "No live UI runs~%")))))

(define-tool "ui-tree"
    (args :description "Outline of a run's UI tree, a node per line with its path in brackets (verbose: plists). run: optional with one run."
          :needs (repl:repl-eval) :lisp-only t :group :ui :image-needs (:ui-protocol))
    (input-schema +ui-run+ +ui-path+
                  '("depth" "integer" nil)
                  '("verbose" "boolean" nil)
                  +connection+)
  (multiple-value-bind (conn name) (ui-connection args "ui-tree")
    (second (ui-request conn name :tree :run (arg-string args "run")
                        :keys (list :path (ui-path-argument args "path")
                                    :depth (arg-int args "depth")
                                    :verbose (arg-bool args "verbose"))))))

(define-tool "ui-find"
    (args :description "Nodes that match every criterion, one per line: the path (a JSON array of keys, as ui-act takes it), role, name."
          :needs (repl:repl-eval) :lisp-only t :group :ui :image-needs (:ui-protocol))
    (apply #'input-schema +ui-run+ (append +ui-criteria+ (list +connection+)))
  (multiple-value-bind (conn name) (ui-connection args "ui-find")
    (render-ui-matches
     (second (ui-request conn name :find :run (arg-string args "run") :keys (ui-criteria-keys args))))))

(define-tool "ui-act"
    (args :description "Act on the node at path (from ui-find): the changed and closed paths, then the changed subtrees."
          :kind :write :needs (repl:repl-eval) :lisp-only t :group :ui :image-needs (:ui-protocol))
    (input-schema +ui-run+
                  '("path" "array" nil :required t)
                  `("action" "string" nil :required t :enum ,*ui-actions*)
                  '("value" :omit "String, number, boolean or array of strings")
                  +connection+)
  (multiple-value-bind (conn name) (ui-connection args "ui-act")
    (multiple-value-bind (action action-name) (ui-action-argument args)
      (multiple-value-bind (value value-p) (ui-value-argument args)
        (let ((path (ui-path-argument args "path"))
              (run (arg-string args "run")))
          (flet ((act (approve)
                   (ui-request conn name :act :run run
                               :keys (list :path path :action action :value value
                                           :value-p value-p :approve approve))))
            (let ((answer (act nil)))
              (when (eq (first answer) :ask)
                ;; the run's policy asks. The image invoked DENY, so nothing
                ;; happened; the person decides, never an argument of this call
                (let ((run (or (second answer) run))
                      (caller (ui-caller)))
                  (unless (ui-approved-p caller action-name path run)
                    (error 'ui-approval-declined :caller caller :action action-name :path path :run run))
                  (setf answer (act t))
                  (when (eq (first answer) :ask)
                    (error 'ui-image-error :message "The run asked for approval again after it was given"))))
              ;; RESOLVED: the run the image acted on, also when `run` was left out
              (destructuring-bind (ops changed closed outlines &optional resolved) (rest answer)
                (with-text (s)
                  (format s "~A ~A~@[ in ~A~]: ~D op~:P~%" action-name (ui-path-json path) (or resolved run) ops)
                  (when changed
                    (format s "changed:~{ ~A~}~%" (mapcar #'ui-path-json changed)))
                  (when closed
                    (format s "closed:~{ ~A~}~%" (mapcar #'ui-path-json closed)))
                  (dolist (outline outlines)
                    (when outline (write-string outline s))))))))))))

(define-tool "ui-wait"
    (args :description "Wait until a node matches the ui-find criteria; the matches."
          :needs (repl:repl-eval) :lisp-only t :group :ui :image-needs (:ui-protocol))
    (apply #'input-schema +ui-run+
           (append +ui-criteria+
                   (list '("timeout" "integer" "Seconds (default 10)") +connection+)))
  (multiple-value-bind (conn name) (ui-connection args "ui-wait")
    (let* ((given (arg args "timeout"))
           (seconds (max 0 (cond ((integerp given) given)
                                 ((realp given) (float given 1d0))
                                 (t (or (arg-int args "timeout") 10)))))
           (run (arg-string args "run"))
           (answer (ui-request conn name :wait :run run
                               :keys (list* :timeout seconds (ui-criteria-keys args))
                               :timeout (+ seconds *ui-call-timeout*))))
      (when (eq (first answer) :timeout)
        (error 'ui-wait-timed-out :seconds seconds :criteria (ui-criteria-words args) :run run))
      (render-ui-matches (second answer)))))

(defun ui-capture-result (path answer)
  "ANSWER of :capture for PATH as ui-capture returns it (#151): (values text
blocks) for a PNG, text alone for an image with no PNG encoder or any other capture."
  (destructuring-bind (kind &rest more) (rest answer)
    (case kind
      (:png
       (destructuring-bind (width height size data) more
         (values (format nil "Captured ~A: ~Dx~D PNG, ~D bytes~%" (ui-path-json path) width height size)
                 (list (mcp:json-object "type" "image" "mimeType" "image/png"
                                        "data" (if (stringp data)
                                                   data
                                                   (stack-encoding:encode
                                                    (make-array (length data) :element-type '(unsigned-byte 8)
                                                                              :initial-contents data)
                                                    :encoding :base64)))))))
      (:no-png
       (destructuring-bind (width height reason) more
         (format nil "Captured ~A: ~Dx~D image, no PNG: ~A~%" (ui-path-json path) width height reason)))
      (t (format nil "~A~%" kind)))))

(define-tool "ui-capture"
    (args :description "Capture the node at path (a backend with :capture): an image as a PNG image block, else printed."
          :needs (repl:repl-eval) :lisp-only t :group :ui :image-needs (:ui-protocol :ui-capture))
    (input-schema +ui-run+ +ui-path+ +connection+)
  (multiple-value-bind (conn name) (ui-connection args "ui-capture")
    (let ((path (ui-path-argument args "path")))
      (ui-capture-result path (ui-request conn name :capture :run (arg-string args "run")
                                          :keys (list :path path))))))

;;; Resource lisp-ui://{run}/tree, and its watcher.

(defparameter +ui-uri-scheme+ "lisp-ui://")
(defparameter +ui-tree-suffix+ "/tree")

(defun ui-tree-uri-run (uri)
  "The run name in URI when it is lisp-ui://{run}/tree, else NIL."
  (and (stringp uri)
       (alexandria:starts-with-subseq +ui-uri-scheme+ uri)
       (alexandria:ends-with-subseq +ui-tree-suffix+ uri)
       (> (length uri) (+ (length +ui-uri-scheme+) (length +ui-tree-suffix+)))
       (subseq uri (length +ui-uri-scheme+) (- (length uri) (length +ui-tree-suffix+)))))

(defun ui-run-live-on-p (conn name run)
  "True when the image of connection NAME (CONN) is a Lisp image with a live
ui-protocol run RUN. An image that cannot be asked (gone, busy past the
timeout) counts as not having it: the call that then reads from it says why."
  (and (repl:repl-connected-p conn)
       (lisp-connection-p conn)
       (handler-case (member run (second (ui-request conn name :list)) :key #'first :test #'string=)
         (ui-protocol-missing () nil)
         (repl:repl-error () nil))
       t))

(defun ui-resource-connection (run)
  "→ (values connection name), where the lisp-ui:// resource of RUN reads:
the session's default connection when its image has the run, else the one
other connection whose image has it."
  (multiple-value-bind (connections default) (connections-snapshot)
    (let ((default-entry (assoc default connections :test #'equal)))
      (if (and default-entry (ui-run-live-on-p (cdr default-entry) (car default-entry) run))
          (values (cdr default-entry) (car default-entry))
          (let ((others (loop for (name . conn) in connections
                              when (and (not (equal name default))
                                        (not (connection-dead-reason name))
                                        (ui-run-live-on-p conn name run))
                                collect (cons name conn))))
            (cond ((null default-entry) (error 'no-connection))
                  ((and others (null (rest others)))
                   (values (cdr (first others)) (car (first others))))
                  (others
                   (bad-argument "Several connections have a UI run named ~A: ~{~A~^, ~}. Make one the default."
                                 run (mapcar #'car others)))
                  ;; the default connection says why it cannot
                  (t (values (cdr default-entry) (car default-entry)))))))))

(defun ui-tree-text (run)
  "The outline of RUN's whole tree, for the resource."
  (multiple-value-bind (conn name) (ui-resource-connection run)
    (second (ui-request conn name :tree :run run))))

(define-resource-template "lisp-ui://{run}/tree"
    (:name "lisp-ui-tree" :group :ui
     :description "Outline of a ui-protocol run's tree. Subscribe to be told when it changes.")
  ;; a subscriber is told after each commit
  (ui-tree-text run))

(defun ui-tree-digest (conn name run last seconds)
  "One long poll: a digest of RUN's tree in the image of NAME (CONN), at once
when it is not LAST, else after the run's next commit or SECONDS. The image
watches the run (ui-watch) for as long as this call lasts."
  (second (ui-request conn name :watch :run run :keys (list :last last :seconds seconds)
                      :timeout (+ seconds *ui-call-timeout*))))

(defun ui-watch-loop (server state space session uri run conn name last)
  "Tell the subscribers of URI in SESSION after every commit of RUN, from the
digest LAST on, while the subscription, the session and connection NAME
(CONN) last. A level-triggered long poll: a commit between two polls shows
as a new digest, and commits that land together share one notification."
  (flet ((wanted-p ()
           (and (mcp:resource-subscribed-p server uri session)
                (space-live-p space :state state)
                (bt2:with-lock-held ((state-lock state))
                  (alexandria:when-let ((entry (gethash name (space-entries space))))
                    (and (eq conn (entry-connection entry))
                         (not (entry-dead entry)))))
                (repl:repl-connected-p conn))))
    (loop while (wanted-p)
          do (let ((digest (ui-tree-digest conn name run last *ui-watch-seconds*)))
               (unless (eql digest last)
                 (setf last digest)
                 (when (wanted-p)
                   (mcp:notify-resources-updated server uri)))))))

(defun prepare-ui-watch (uri &key (server *server*) (state *state*))
  "For a subscription to URI in the current session: NIL unless URI is a
lisp-ui:// tree and this session has no watcher for it yet; else a function
that starts the watcher thread, to call once the subscription is recorded.
The run is found and its tree read here, in the request's thread, so the
first commit after the subscription counts, and a run that cannot be watched
refuses the subscription (the tool error, as an MCP error)."
  (alexandria:when-let ((run (and (group-on-p :ui :state state) (ui-tree-uri-run uri))))
    (let ((space (current-space state))
          (session mcp:*mcp-session*))
      (unless (bt2:with-lock-held ((state-lock state))
                (member uri (space-ui-watches space) :test #'string=))
        (multiple-value-bind (conn name)
            (resource-text (lambda () (ui-resource-connection run)))
          (let ((baseline (resource-text (lambda () (ui-tree-digest conn name run nil 0))))
                (root *request-root*)
                (io (mapcar #'symbol-value *io-syntax-specials*)))
            (lambda ()
              (when (bt2:with-lock-held ((state-lock state))
                      (unless (member uri (space-ui-watches space) :test #'string=)
                        (push uri (space-ui-watches space))
                        t))
                (bt2:make-thread
                 (lambda ()
                   (progv *io-syntax-specials* io
                     (let ((*state* state) (*server* server) (*space* space)
                           (mcp:*mcp-session* session) (*request-root* root))
                       (unwind-protect
                            ;; a thread boundary: the watcher ends quietly when the
                            ;; image, the run or its UI thread goes away
                            (handler-case
                                (ui-watch-loop server state space session uri run conn name baseline)
                              ((or lisp-mcp-error repl:repl-error) (e)
                                (server-log "lisp-mcp: the watcher of ~A ended: ~A" uri e)))
                         (bt2:with-lock-held ((state-lock state))
                           (setf (space-ui-watches space)
                                 (remove uri (space-ui-watches space) :test #'string=)))))))
                 :name (format nil "lisp-mcp ui watch ~A" run))))))))))
