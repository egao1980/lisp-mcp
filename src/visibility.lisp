(in-package #:lisp-mcp)

;;; 0.14.0 (#43): tools/list shows a tool when some live connection can run
;;; it. Which ones is a rules question, so it is a logic-protocol Datalog
;;; program (one per server state) and not code here. The facts come from the
;;; connections and from each tool's DEFINE-TOOL :needs / :lisp-only; the rules
;;; are *VISIBILITY-RULES*. Connect and disconnect update the facts; a delta
;;; that touches VISIBLE sends notifications/tools/list_changed. A hidden tool
;;; can still be called (clients cache lists): it answers as before, with the
;;; CAPABILITY-MISSING or NO-CONNECTION tool error.
;;;
;;; Facts
;;;   (tool T)                 every tool of the server's groups
;;;   (needs T CAP)            repl-protocol capability T uses on a connection
;;;   (lisp-only T)            only a Common Lisp image can run T
;;;   (connection N)           each live connection
;;;   (capability N CAP)       REPL-PROTOCOL:REPL-CAPABILITIES of N
;;;   (language N LANG)        CONNECTION-INFO-LANGUAGE of N
;;;   (tool-list MODE)         the server's --tool-list

;;; 0.25.0 (#148): what a tool needs of the image itself, past the runtime's
;;; capabilities. The ui tools need ui-protocol's agent access loaded, and
;;; ui-capture a live run whose backend captures. PROBE-UI asks the image and
;;; NOTE-IMAGE-FEATURES swaps the facts.
;;;   (needs-image T F)        tool T needs feature F of the image (*TOOL-IMAGE-NEEDS*)
;;;   (image-has N F)          the image of connection N has F now

(defparameter *tool-image-needs*
  '(("ui-list" :ui-protocol) ("ui-tree" :ui-protocol) ("ui-find" :ui-protocol)
    ("ui-act" :ui-protocol) ("ui-wait" :ui-protocol)
    ("ui-capture" :ui-protocol :ui-capture))
  "0.25.0 (#148): (tool feature …), the image features a tool needs: the
NEEDS-IMAGE facts.")

(defparameter *image-feature-words*
  '((:ui-protocol "ui-protocol" "no ui-protocol 0.3.0 or newer loaded")
    (:ui-capture "a UI run that can capture" "no live ui-protocol run whose backend has :capture"))
  "(feature need lack): the words repl-list uses for an image feature a tool
needs and for a connection that lacks it.")

(defparameter *visibility-rules*
  (list
   ;; a tool that needs nothing of a connection is always listed
   (logic:rule (gated ?tool) :- (needs ?tool ?cap))
   (logic:rule (gated ?tool) :- (lisp-only ?tool))
   (logic:rule (gated ?tool) :- (needs-image ?tool ?feature))
   (logic:rule (visible ?tool) :- (tool ?tool) (not (gated ?tool)))
   ;; any other one when one connection has all it needs
   (logic:rule (lacks ?tool ?conn) :- (needs ?tool ?cap) (connection ?conn) (not (capability ?conn ?cap)))
   (logic:rule (lacks ?tool ?conn) :- (lisp-only ?tool) (connection ?conn) (not (language ?conn :common-lisp)))
   ;; 0.25.0 (#148): and its image has what the tool needs of it
   (logic:rule (lacks ?tool ?conn) :- (needs-image ?tool ?feature) (connection ?conn) (not (image-has ?conn ?feature)))
   (logic:rule (runs-on ?tool ?conn) :- (tool ?tool) (connection ?conn) (not (lacks ?tool ?conn)))
   (logic:rule (visible ?tool) :- (runs-on ?tool ?conn))
   ;; the tool-list modes
   (logic:rule (live) :- (connection ?conn))
   (logic:rule (visible ?tool) :- (tool ?tool) (tool-list :all))
   (logic:rule (visible ?tool) :- (tool ?tool) (tool-list :all-until-connected) (not (live))))
  "Which tools tools/list shows (see the facts above).")

(defun tool-capabilities (name)
  "Capability keywords tool NAME needs on a connection, from its :needs."
  (remove-duplicates
   (loop for need in (first (gethash name *tool-needs*))
         collect (if (keywordp need)
                     need
                     (or (repl:operation-capability need)
                         (error "Tool ~A needs ~S, which no repl-protocol capability covers" name need))))))

(defun tool-facts (state)
  "Facts of the tools STATE's groups offer."
  (loop for (name) in *tools*
        when (group-on-p (tool-group name) :state state)
          nconc (list* `(tool ,name)
                       (append (mapcar (lambda (cap) `(needs ,name ,cap)) (tool-capabilities name))
                               (and (second (gethash name *tool-needs*)) `((lisp-only ,name)))
                               (mapcar (lambda (feature) `(needs-image ,name ,feature))
                                       (rest (assoc name *tool-image-needs* :test #'string=)))))))

(defun connection-facts (name conn &key (state *state*))
  "Facts of connection NAME (CONN): its capabilities and language. Asks the
session its language once (CONNECTION-LANGUAGE); a session that cannot say
is :UNKNOWN."
  (let ((language (handler-case (connection-language conn :state state)
                    (repl:repl-error () :unknown))))
    (list* `(connection ,name) `(language ,name ,language)
           (mapcar (lambda (cap) `(capability ,name ,cap)) (repl:repl-capabilities conn)))))

(defun visibility-program (&key (state *state*))
  "STATE's visibility program, built on first use. Call with its visibility lock held."
  (or (state-visibility state)
      (setf (state-visibility state)
            (logic:make-program
             :rules *visibility-rules*
             :facts (append (tool-facts state)
                            `((tool-list ,(state-tool-list state)))
                            (loop for facts being the hash-values of (state-connection-facts state)
                                  append facts))))))

(defun tools-list-changed (state)
  "Tell STATE's MCP client its tool list changed."
  (alexandria:when-let ((server (state-server state)))
    (mcp:notify-tools-list-changed server)))

(defun replace-connection-facts (name compute &key (state *state*))
  "Under STATE's visibility lock, replace the facts of connection NAME with
what COMPUTE gives for (old-facts present-p): (values new-facts keep-p); with
KEEP-P false NAME has no facts any more. When that changes the listed tools,
the client is told. → true then."
  (let ((changed nil))
    (bt2:with-lock-held ((state-visibility-lock state))
      (let ((program (visibility-program :state state))) ; from the facts before this change
        (multiple-value-bind (old present) (gethash name (state-connection-facts state))
          (multiple-value-bind (new keep) (funcall compute old present)
            (if keep
                (setf (gethash name (state-connection-facts state)) new)
                (remhash name (state-connection-facts state)))
            (let ((delta (logic:update program
                                       :assert (set-difference new old :test #'equal)
                                       :retract (set-difference old new :test #'equal))))
              (setf changed (some (lambda (fact) (eq (first fact) 'visible))
                                  (append (logic:delta-added delta) (logic:delta-removed delta)))))))))
    (when changed (tools-list-changed state))
    changed))

(defun note-connection (name conn &key (state *state*))
  "Connection NAME is now CONN (NIL: it went away): its facts replace the old
ones. When that changes the listed tools, the client is told. → true then."
  (let ((new (and conn (connection-facts name conn :state state))))
    (replace-connection-facts name
                              (lambda (old present)
                                (declare (ignore old present))
                                (values new (and conn t)))
                              :state state)))

(defun note-image-features (name features &key (state *state*))
  "0.25.0 (#148): the image of connection NAME has FEATURES now (keywords of
*TOOL-IMAGE-NEEDS*): its IMAGE-HAS facts are replaced. Nothing for a name
with no facts (it disconnected or died meanwhile). → true when the listed
tools changed; the client is told then."
  (replace-connection-facts name
                            (lambda (old present)
                              (values (and present
                                           (append (remove 'image-has old :key #'first)
                                                   (mapcar (lambda (feature) `(image-has ,name ,feature))
                                                           features)))
                                      present))
                            :state state))

;;; 0.14.2 (#66): a connection the image ended (it exited, its socket closed)
;;; stays registered, marked dead, until repl-disconnect; its facts go at once,
;;; so its tools leave the list. Two ways in: repl-protocol's :CLOSED event
;;; (Swank, Slynk: the reader sees the socket close) and a call that fails with
;;; REPL-CONNECTION-ERROR on a connection that is no longer connected (any
;;; backend, also one without the event).

(defun connection-died (name conn reason &key (state *state*))
  "Connection NAME (CONN) was ended by the image for REASON: mark it dead and
drop its visibility facts. Once: NIL when NAME is no longer CONN
(disconnected, replaced) or is already dead. → true when marked."
  (when (bt2:with-lock-held ((state-lock state))
          (and (eq conn (gethash name (state-connections state)))
               (not (nth-value 1 (gethash name (state-dead state))))
               (setf (gethash name (state-dead state)) (or reason "connection closed"))))
    (note-connection name nil :state state)
    (let ((*state* state))
      (notify-log "warning" (format nil "repl/~A" name)
                  "~A is dead: ~A. Its tools are hidden; repl-disconnect removes it." name reason))
    t))

(defun connection-dead-reason (name &key (state *state*))
  "Why connection NAME is dead, or NIL while it lives."
  (bt2:with-lock-held ((state-lock state))
    (values (gethash name (state-dead state)))))

(defun note-lost-connections (reason &key (state *state*))
  "Mark dead, for REASON, every connection of STATE that is no longer connected."
  (when state
    (loop for (name . conn) in (bt2:with-lock-held ((state-lock state))
                                 (loop for name being the hash-keys of (state-connections state)
                                         using (hash-value c)
                                       collect (cons name c)))
          unless (ignore-errors (repl:repl-connected-p conn))
            do (connection-died name conn reason :state state))))

(defun visible-tool-names (&key (state *state*))
  "Names of the tools STATE lists now, in catalog order."
  (let ((visible (bt2:with-lock-held ((state-visibility-lock state))
                   (mapcar (lambda (answer) (cdr (assoc '?tool answer)))
                           (logic:query (visibility-program :state state) '(visible ?tool))))))
    (loop for (name) in (reverse *tools*)
          when (member name visible :test #'string=) collect name)))

(defun hidden-tool-names (&key (state *state*))
  "Names of the tools of STATE's groups it does not list now, in catalog order."
  (let ((visible (visible-tool-names :state state)))
    (loop for (name) in (reverse *tools*)
          when (and (group-on-p (tool-group name) :state state)
                    (not (member name visible :test #'string=)))
            collect name)))

;;; Why a tool is listed or hidden: the program's proof, in words.

(defun listed-reason (proof)
  "Words for PROOF of (visible T): the premise that made it."
  (let ((premises (mapcar #'logic:proof-fact (logic:proof-premises proof))))
    (or (loop for fact in premises
              when (eq (first fact) 'runs-on)
                return (format nil "connection ~A can run it" (third fact))
              when (eq (first fact) 'tool-list)
                return (format nil "the tool list mode is ~(~A~)" (second fact)))
        "it needs no connection")))

(defun lack-reason (proof)
  "Words for PROOF of (lacks T N): the fact N does not have."
  (let ((missing (first (logic:proof-negated proof))))
    (case (first missing)
      (capability (format nil "no ~(~A~)" (third missing)))
      ;; 0.25.0 (#148)
      (image-has (or (third (assoc (third missing) *image-feature-words*))
                     (format nil "no ~(~A~)" (third missing))))
      (t "not a Common Lisp image"))))

(defun tool-visibility-text (name &key (state *state*))
  "Why tool NAME is listed or hidden on STATE's server, from the visibility
program's proof (listed) or the proofs of what each connection lacks (hidden)."
  (bt2:with-lock-held ((state-visibility-lock state))
    (let ((program (visibility-program :state state)))
      (flet ((answers (pattern var)
               (mapcar (lambda (answer) (cdr (assoc var answer))) (logic:query program pattern))))
        (if (not (logic:holds-p program `(tool ,name)))
            (format nil "No tool ~A on this server~%" name)
            (let ((why (logic:explain program `(visible ,name))))
              (if (typep why 'logic:proof)
                  (format nil "~A is listed: ~A.~%" name (listed-reason why))
                  (let ((needs (append (mapcar #'string-downcase (answers `(needs ,name ?cap) '?cap))
                                       ;; 0.25.0 (#148)
                                       (mapcar (lambda (feature)
                                                 (or (second (assoc feature *image-feature-words*))
                                                     (string-downcase feature)))
                                               (answers `(needs-image ,name ?feature) '?feature))
                                       (and (logic:holds-p program `(lisp-only ,name)) '("a Common Lisp image"))))
                        (connections (answers '(connection ?conn) '?conn)))
                    (with-output-to-string (s)
                      (format s "~A is hidden: it needs ~{~A~^, ~}~:[; nothing is connected (repl-spawn, repl-connect).~;.~]~%"
                              name needs connections)
                      (dolist (conn (sort connections #'string<))
                        (alexandria:when-let ((lack (logic:explain program `(lacks ,name ,conn))))
                          (when (typep lack 'logic:proof)
                            (format s "  ~A: ~A~%" conn (lack-reason lack))))))))))))))
