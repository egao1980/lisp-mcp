(in-package #:lisp-mcp)

;;; Notifications to the MCP client: log messages, progress, and resource
;;; updates driven by events from connected images.

(defvar *server* nil "The MCP-SERVER being served.")

(defvar *server-log* nil
  "#117: the stream the server writes its own notes to (--log FILE), or NIL for
none. Never the client: stdout is the stdio channel and a client prints a
stdio server's stderr in its console.")

(defvar *server-log-lock* (bt2:make-lock :name "lisp-mcp server log"))

(defun server-log (control &rest args)
  "Write a time-stamped line to *SERVER-LOG*, when there is one."
  (alexandria:when-let ((stream *server-log*))
    (bt2:with-lock-held (*server-log-lock*)
      (ignore-errors
        (multiple-value-bind (s m h d mo y) (decode-universal-time (get-universal-time))
          (format stream "~&~4,'0D-~2,'0D-~2,'0DT~2,'0D:~2,'0D:~2,'0D ~?~%" y mo d h m s control args))
        (finish-output stream)))))

(defun server-log-stream ()
  "Where load output and other stray text go: *SERVER-LOG*, or a sink."
  (or *server-log* (make-broadcast-stream)))

(defun note-logs-wanted (&key (state *state*) (session mcp:*mcp-session*))
  "#117: the client of SESSION sent logging/setLevel."
  (when state
    (bt2:with-lock-held ((state-lock state))
      (setf (gethash session (state-log-sessions state)) t))))

(defun logs-wanted-p (&key (state *state*) (session mcp:*mcp-session*) (server *server*))
  "True when the client of SESSION asked for log messages (logging/setLevel), or
the server has a default level (MCP:MCP-SERVER-LOG-LEVEL)."
  (or (and server (mcp:mcp-server-log-level server) t)
      (and state
           (bt2:with-lock-held ((state-lock state))
             (values (gethash session (state-log-sessions state)))))))

(defun notify-log (level logger control &rest args)
  "Send an MCP log message, only to a client session that asked for log messages
with logging/setLevel (#105, #117: a client that did not ask prints them in its
console), then filtered by its level."
  (when (and *server* (logs-wanted-p))
    (mcp:mcp-log *server* level (apply #'format nil control args) :logger logger)))

(defun notify-image-log (level logger control &rest args)
  "An image event (output, debugger) as a log message: as NOTIFY-LOG (#105)."
  (apply #'notify-log level logger control args))

(defun progress (done total control &rest args)
  "Report progress of the tool call being handled (sent only when the client
asked for it with a progressToken)."
  (when *server*
    (mcp:send-progress *server* done :total total :message (apply #'format nil control args))))

(defun call-with-progress (items message function)
  "Call FUNCTION on each of ITEMS, reporting progress about every 5 %."
  (let* ((total (length items))
         (step (max 1 (floor total 20))))
    (loop for item in items
          for i from 1
          collect (prog1 (funcall function item)
                    (when (or (= i total) (zerop (mod i step)))
                      (progress i total "~A ~D/~D" message i total))))))

(defun output-uri (name) (format nil "repl://~A/output" name))
(defun debugger-uri (name) (format nil "repl://~A/debugger" name))

(defun wire-indentation-spec (spec)
  "Distinguished-argument count from a Swank/Slynk indentation spec: an integer,
or a list whose &BODY marks the body."
  (cond ((integerp spec) spec)
        ((listp spec)
         (position-if (lambda (x)
                        (equal (if (repl:wire-symbol-p x) (repl:wire-symbol-name x) (and (symbolp x) (symbol-name x)))
                               "&BODY"))
                      spec))
        (t nil)))

(defun record-image-indentation (entries)
  "Keep the image's indentation hints: (name spec [packages]) or (name . spec)."
  (bt2:with-lock-held ((state-lock *state*))
    (dolist (entry entries)
      (when (and (consp entry) (stringp (first entry)))
        (let ((spec (wire-indentation-spec (if (consp (rest entry)) (second entry) (rest entry)))))
          (when spec
            (push (cons (first entry) spec) (state-image-indentation *state*)))))))
  ;; re-apply on the next edit
  (setf (cache-indentation-generation (state-cache)) nil))

(defun connection-listener (name &optional conn)
  "Event listener for connection NAME (CONN): turns image events into MCP notifications
(only when the server offers an image group; indentation hints are kept anyway).
Trace entries are kept for the connection's next result (TAKE-TRACE): a traced
run can send thousands, too many for a log message each. :CLOSED (the image
ended the connection, #66) marks it dead (CONNECTION-DIED) in any case."
  (let* ((server *server*) (state *state*)
         ;; #117, #118: the session that made the connection hears its events
         (space (current-space state))
         (notify (image-tools-p :state state)))
    (lambda (kind data)
      (let ((*server* server) (*state* state) (*space* space) (mcp:*mcp-session* (space-key space)))
        (when (and (eq kind :closed) conn)
          (connection-died name conn data :state state))
        (case (if (or notify (eq kind :indentation)) kind :ignored)
          (:output
           (when server (mcp:notify-resources-updated server (output-uri name)))
           (notify-image-log "info" (format nil "repl/~A" name) "~A" data))
          (:debug
           (when server (mcp:notify-resources-updated server (debugger-uri name)))
           (notify-image-log "warning" (format nil "repl/~A" name)
                             "~A entered the debugger (level ~A): ~A~%Use debug-state, debug-backtrace, debug-invoke-restart."
                             name (repl:debugger-state-level data) (repl:debugger-state-condition data)))
          (:debug-return
           (when server (mcp:notify-resources-updated server (debugger-uri name))))
          (:trace
           (note-trace name (princ-to-string data) :state state))
          (:indentation
           (record-image-indentation data)))
        ;; H4b: the per-state hook sees every event, whether or not the
        ;; server notifies; read now, so it can be set or cleared at any time
        (alexandria:when-let ((hook (state-connection-hook state)))
          (funcall hook name kind data))))))

(defun watch-connection (name conn)
  (setf (repl:repl-event-listener conn) (connection-listener name conn))
  conn)

;;; Indentation for edits: the standard table, the image's hints, then the
;;; project's own macros.

(defun indentation-current-p (scope)
  "True when the indentation was learned from SCOPE's files and no macro or
package form changed since (#91: as far as the index has seen; INDEX-SCOPE
looks)."
  (let ((cache (state-cache)))
    (equal (cache-indentation-generation cache)
           (list (index-indent-generation (state-index)) (namestring scope)))))

(defvar *indentation-lock* (bt2:make-lock :name "lisp-mcp indentation")
  "#125: one rebuild of the indentation table at a time.")

(defun prepare-indentation (sources &key (scope (state-root *state*)) packages partial)
  "Indentation from the standard table, the image's hints and the &body
macros of SOURCES, the files of SCOPE (a directory; #91: its macro heads, with
PACKAGES the package model of its files); kept until a macro or package form
changes or another SCOPE is asked for. #125: built in a table of its own, then
put in place: calls on other threads keep reading a whole table. #213: PARTIAL,
SOURCES are not all of SCOPE's: a table already learned from SCOPE stays, and
the new one is not kept for a call that has them all."
  (let ((cache (state-cache)))
    (bt2:with-lock-held (*indentation-lock*)
      (unless (if partial
                  (equal (second (cache-indentation-generation cache)) (namestring scope))
                  (indentation-current-p scope))
        (let ((generation (if partial :partial (index-indent-generation (state-index))))
              (table (make-hash-table :test #'equal))
              (hints (reverse (state-image-indentation *state*))))
          (let ((src:*indentation* table))
            (src:reset-indentation)
            (loop for (name . spec) in hints
                  do (src:set-indentation name spec))
            (src:learn-indentation sources :packages packages))
          (setf src:*indentation* table
                (cache-indentation-generation cache) (list generation (namestring scope))))))))
