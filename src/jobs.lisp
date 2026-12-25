(in-package #:lisp-mcp)

;;; Background jobs. A call to one of *JOB-TOOLS* runs in a worker thread;
;;; the call waits up to its timeout for it. If the work outlasts that, the
;;; remote evaluation keeps running (the worker keeps waiting on the wire),
;;; the call returns a job id, and the result is reported with a log message
;;; when it is done and kept for job-status / job-wait.

(defparameter *job-key-ignored-arguments* '("timeout" "verbose")
  "Arguments that do not make two calls different jobs.")

(defvar *job-wait-limit* 300 "Most seconds one job-wait call blocks.")
(defvar *finished-jobs-kept* 32 "Finished jobs kept for job-status; older ones are dropped.")

(define-condition job-error (lisp-mcp-error) ())

(define-condition unknown-job (job-error bad-argument) ()
  (:documentation "No job with the id the client gave."))

(defclass job ()
  ((id :initarg :id :reader job-id)
   (tool :initarg :tool :reader job-tool)
   (key :initarg :key :reader job-key
        :documentation "Tool and arguments: a running job with the same key is not started again.")
   (connection :initarg :connection :initform nil :reader job-connection
               :documentation "Connection the job runs on, for job-cancel.")
   (thread :initarg :thread :initform nil :reader job-interrupt-thread
           :documentation "Image thread to interrupt (a channel's), or NIL for the newest worker.")
   (started :initform (get-internal-real-time) :reader job-started)
   (finished :initform nil :accessor job-finished
             :documentation "Internal real time the job ended, or NIL while it runs.")
   (state :initform :running :accessor job-state :type (member :running :done :failed :debugger)
          :documentation ":DEBUGGER: the job's request waits in the debugger for a restart.")
   (result :initform nil :accessor job-result
           :documentation "Result text (already bounded), or the report of the error that ended the job.")
   (condition :initform nil :accessor job-condition
              :documentation "The error that ended the job, re-signalled to a caller still waiting.")
   (detached :initform nil :accessor job-detached
             :documentation "True once a call returned this job's id instead of its result.")
   (reported :initform nil :accessor job-reported
             :documentation "True once FINISH-JOB has sent the log message and run the hook: waiters wake then.")))

;; #153: the readers lisp-mcp exports
(setf (documentation 'job-id 'function) "JOB's id string (j1, j2 …), as job-status and job-wait take it."
      (documentation 'job-state 'function) "JOB's state: :RUNNING, :DONE, :FAILED or :DEBUGGER (its request waits in the debugger)."
      (documentation 'job-result 'function) "JOB's result text (bounded), or the report of the error that ended it; NIL while it runs."
      (documentation 'job-connection 'function) "The connection JOB runs on, or NIL."
      (documentation 'job-interrupt-thread 'function) "The image thread job-cancel interrupts for JOB (a channel's), or NIL for the newest worker.")

(defun job-tool-p (name)
  "Seconds before a call of tool NAME continues as a job, or NIL: it never does."
  (alexandria:when-let ((tool (find-tool name)))
    (tool-def-job-timeout tool)))

(defun job-running-p (job)
  "True while JOB runs (its state is :RUNNING)."
  (eq (job-state job) :running))

(defun job-end-phrase (state)
  "How a job that ended in STATE is told: finished, failed, is in the debugger."
  (ecase state
    (:done "finished")
    (:failed "failed")
    (:debugger "is in the debugger")))

(defparameter +job-debugger-advice+
  "Its request waits in the debugger until a restart is chosen: call debug-invoke-restart (debug-backtrace, debug-frame-locals and inspect-condition look first)."
  "The line a job that ended in the debugger is told with.")

(defun job-seconds (job)
  "Whole seconds JOB has run: until it ended, or until now while it runs."
  (round (- (or (job-finished job) (get-internal-real-time)) (job-started job))
         internal-time-units-per-second))

(defun job-arguments-key (tool args)
  "TOOL and its arguments, sorted, as text; *JOB-KEY-IGNORED-ARGUMENTS* left out."
  (let ((pairs (and (hash-table-p args)
                    (loop for k being the hash-keys of args using (hash-value v)
                          unless (member k *job-key-ignored-arguments* :test #'string=)
                            collect (cons k v)))))
    (format nil "~A~{ ~A=~S~}" tool
            (loop for (k . v) in (sort pairs #'string< :key #'car) append (list k v)))))

(defun job-summary (job)
  "The key, short: what the job is."
  (let ((key (job-key job)))
    (if (> (length key) 100) (format nil "~A…" (subseq key 0 100)) key)))

(defun find-job (id &key (state *state*))
  (bt2:with-lock-held ((state-lock state))
    (or (find (string-trim " " id) (state-jobs state) :key #'job-id :test #'string-equal)
        (error 'unknown-job
               :format-control "No job ~S. Jobs: ~:[none~;~:*~{~A~^, ~}~]"
               :format-arguments (list id (mapcar #'job-id (state-jobs state)))))))

(defun running-text (job)
  (format nil "Still running as job ~A (~D s); do not start another copy while it is running; the result is reported when done (or call job-status / job-wait).~%"
          (job-id job) (job-seconds job)))

(defun forget-finished-jobs (state)
  "Drop finished jobs past *FINISHED-JOBS-KEPT*. Call with the state lock held."
  (let ((kept 0))
    (setf (state-jobs state)
          (remove-if (lambda (j) (and (not (job-running-p j)) (> (incf kept) *finished-jobs-kept*)))
                     (state-jobs state)))))

;;; The worker

(defun call-transferring-errors (job function)
  "Call FUNCTION in JOB's worker. A REPL-TIMEOUT means the job is still
running: keep waiting. An error is the job's outcome: the TRANSFER-ERROR
restart unwinds to here, and the condition goes to whoever waits for the job
(the worker is a thread boundary, as in lparallel)."
  (restart-case
      (handler-bind ((repl:repl-timeout
                       (lambda (c)
                         (alexandria:when-let ((r (find-restart 'repl:keep-waiting c)))
                           (invoke-restart r))))
                     (error (lambda (c) (invoke-restart 'transfer-error c))))
        (values (funcall function) nil))
    (transfer-error (condition)
      :report "End the job with this error; the caller waiting for it gets it"
      (setf (job-condition job) condition)
      (values nil condition))))

(defun job-uri (id)
  "#117: the resource of job ID; subscribers are told when it ends."
  (format nil "lisp-job://~A" id))

(defun finish-job (job text condition &optional debugger)
  "End JOB with result TEXT, or CONDITION. DEBUGGER: its result is a debugger
state its request waits in (state :DEBUGGER)."
  (let ((state *state*))
    (bt2:with-lock-held ((state-lock state))
      (setf (job-result job) (if condition (format nil "Failed: ~A~%" condition) text)
            (job-state job) (cond (condition :failed) (debugger :debugger) (t :done))
            (job-finished job) (get-internal-real-time))
      (forget-finished-jobs state))
    (unwind-protect
         (when (job-detached job)
           ;; #117: a log message only for a client that asked for them; any
           ;; client learns it from job-wait / job-status, or a subscription to
           ;; the job's resource
           (notify-log (if (or condition debugger) "warning" "notice") "lisp-mcp/jobs"
                       "Job ~A ~A after ~D s: ~A~%~A~:[~;~%~A~]"
                       (job-id job) (job-end-phrase (job-state job)) (job-seconds job) (job-summary job)
                       (job-result-head (job-result job) 3) debugger +job-debugger-advice+)
           (when *server*
             (ignore-errors (mcp:notify-resources-updated *server* (job-uri (job-id job)))))
           ;; H4b: the job's worker thread is a thread boundary, so a hook error
           ;; is logged instead of reaching the thread's debugger
           (alexandria:when-let ((hook (state-job-hook state)))
             (handler-case (funcall hook job)
               (error (e) (server-log "lisp-mcp job hook failed on ~A: ~A" (job-id job) e)))))
      ;; #30: a waiter (job-wait) wakes only once the job is reported
      (bt2:with-lock-held ((state-lock state))
        (setf (job-reported job) t)
        (bt2:condition-broadcast (state-job-cv state))))))

(defun job-result-head (text n)
  "The first N lines of TEXT, with a note when there are more."
  (let ((lines (uiop:split-string (string-right-trim '(#\Newline) text) :separator '(#\Newline))))
    (format nil "~{~A~^~%~}~:[~;~%… (job-status for the rest)~]"
            (subseq lines 0 (min n (length lines))) (> (length lines) n))))

(defun start-job (tool key args handler)
  "Register a running JOB for TOOL and run HANDLER on ARGS in a worker thread."
  (multiple-value-bind (connection thread) (job-connection-of args)
    (let* ((state *state*)
           (job (bt2:with-lock-held ((state-lock state))
                  (let ((job (make-instance 'job :id (format nil "j~D" (incf (state-job-counter state)))
                                                 :tool tool :key key
                                                 :connection connection :thread thread)))
                    (push job (state-jobs state))
                    job)))
           (server *server*) (verbose *verbose*)
           (session mcp:*mcp-session*)
           (space (current-space state))
           (root *request-root*)
           (lines *max-output-lines*) (chars *max-output-chars*) (io (mapcar #'symbol-value *io-syntax-specials*)))
      (bt2:make-thread
       (lambda ()
         (progv *io-syntax-specials* io
           (let ((*state* state) (*server* server) (mcp:*mcp-session* session) (*space* space) (*request-root* root) (*verbose* verbose)
                 (*max-output-lines* lines) (*max-output-chars* chars)
                 ;; progress belongs to the request, which may be over
                 (mcp:*progress-token* nil)
                 (*job-debugger* (list nil)))
             (multiple-value-bind (result condition)
                 (call-transferring-errors job (lambda () (funcall handler args)))
               (finish-job job (if (stringp result) (bound-output tool result) result) condition
                           (and (not condition) (car *job-debugger*) t))))))
       :name (format nil "lisp-mcp job ~A ~A" (job-id job) tool))
      job)))

(defun await-job (job seconds)
  "Wait up to SECONDS for JOB. T when it has finished and been reported."
  (let ((state *state*)
        (deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (bt2:with-lock-held ((state-lock state))
      (loop while (and (not (job-reported job)) (< (get-internal-real-time) deadline))
            do (bt2:condition-wait (state-job-cv state) (state-lock state)
                                   :timeout (max 0.01 (/ (- deadline (get-internal-real-time))
                                                         internal-time-units-per-second))))
      (job-reported job))))

(defun job-outcome (job)
  "JOB's result text; a job that ended with an error signals it again here."
  (if (job-condition job)
      (error (job-condition job))
      (job-result job)))

(defun job-handler (name handler)
  "HANDLER for job tool NAME: run it as a job, wait up to the call's timeout,
then return its result, or the job id while it keeps running. A running job
with the same tool and arguments is not started again."
  (let ((default (job-tool-p name)))
    (lambda (args)
      (let* ((key (job-arguments-key name args))
             (wait (max 1 (or (arg-int args "timeout") default)))
             (state *state*)
             (running (bt2:with-lock-held ((state-lock state))
                        (let ((j (find-if (lambda (j) (and (job-running-p j) (string= key (job-key j))))
                                          (state-jobs state))))
                          (when j (setf (job-detached j) t))
                          j))))
        (if running
            (running-text running)
            (let ((job (start-job name key args handler)))
              (if (await-job job wait)
                  (progn
                    (bt2:with-lock-held ((state-lock state))
                      (unless (job-detached job)
                        (setf (state-jobs state) (remove job (state-jobs state)))))
                    (job-outcome job))
                  ;; it may finish between the wait and this: then it is just done
                  (if (bt2:with-lock-held ((state-lock state))
                        (or (not (job-running-p job))
                            (progn (setf (job-detached job) t) nil)))
                      (job-outcome job)
                      (running-text job)))))))))

(defun add-job-argument (name schema)
  "SCHEMA with a timeout argument when tool NAME is a job tool."
  (alexandria:when-let ((timeout (job-tool-p name)))
    (setf (gethash "timeout" (gethash "properties" schema))
          (mcp:json-object "type" "integer"
                           "description" (format nil "Default ~D s" timeout))))
  schema)

(defun close-state (state)
  "#153: shut STATE down. Clear the connection and job hooks, interrupt running
jobs, then disconnect and remove every connection of the current session space:
a spawned image is killed (see DISCONNECT-CONNECTION), an attached one keeps
running. A REPL-ERROR on one connection is dropped and the rest are still
closed. Idempotent. → NIL"
  (let ((connections '()) (jobs '()))
    ;; one hold: hooks off and both snapshots; no wire call under the lock
    ;; (it is not recursive: REMOVE-CONNECTION takes it itself)
    (bt2:with-lock-held ((state-lock state))
      (setf (state-connection-hook state) nil
            (state-job-hook state) nil
            connections (loop for entry being the hash-values of (state-entries state)
                              collect (cons (entry-name entry) (entry-connection entry)))
            jobs (remove-if-not #'job-running-p (state-jobs state))))
    ;; jobs first, then the connections they run on
    (dolist (job jobs)
      (when (job-connection job)
        (handler-case (repl:repl-interrupt (job-connection job)
                                           :thread (job-interrupt-thread job))
          (repl:repl-error () nil))))
    (loop for (name . conn) in connections
          do (handler-case (disconnect-connection conn :kill t) ; kills only spawned images
               (repl:repl-error () nil))
             (remove-connection name :state state))
    nil))

;;; Tools

(defun render-job-line (job)
  (format nil "~A  ~(~A~)  ~D s  ~A~%" (job-id job) (job-state job) (job-seconds job) (job-summary job)))

(defun render-job (job)
  (with-text (s)
    (write-string (render-job-line job) s)
    (if (job-running-p job)
        (let ((process (and (job-connection job)
                            (ignore-errors (repl:connection-process (job-connection job))))))
          (if (process-stopped-p process)
              ;; #37: a stopped image never finishes the job
              (write-string (stopped-image-note process) s)
              (format s "Still running; job-wait blocks until it is done, job-cancel interrupts it.~%")))
        (write-string (job-result job) s))))

(define-tool "job-list" (args :description "Background jobs: id, state, seconds, tool, arguments." :group :jobs)
    (input-schema)
  (let ((jobs (bt2:with-lock-held ((state-lock *state*)) (copy-list (state-jobs *state*)))))
    (if jobs
        (format nil "~{~A~}" (mapcar #'render-job-line jobs))
        (format nil "No jobs~%"))))

(define-tool "job-status" (args :description "State of a background job, with its result once it is done." :group :jobs :unbounded t)
    (input-schema '("id" "string" nil :required t))
  (render-job (find-job (require-arg args "id"))))

(define-tool "job-wait" (args :description "Wait (bounded) for a job; returns its status and result." :group :jobs :unbounded t)
    (input-schema '("id" "string" nil :required t)
                  '("timeout" "integer" "Default 60, at most 300"))
  (let ((job (find-job (require-arg args "id"))))
    ;; #37: a job on a stopped image cannot finish: report it at once
    (unless (and (job-running-p job) (job-connection job)
                 (process-stopped-p (ignore-errors (repl:connection-process (job-connection job)))))
      (await-job job (min *job-wait-limit* (max 1 (arg-int args "timeout" 60)))))
    (render-job job)))

(define-tool "job-cancel" (args :description "Interrupt a running job; it then reports the debugger state."
                                :kind :write :group :jobs)
    (input-schema '("id" "string" nil :required t))
  (let ((job (find-job (require-arg args "id"))))
    (cond ((not (job-running-p job))
           (format nil "Job ~A is not running (~(~A~))~%" (job-id job) (job-state job)))
          ((null (job-connection job))
           (bad-argument "Job ~A has no connection to interrupt" (job-id job)))
          (t (handler-case (repl:repl-interrupt (job-connection job) :thread (job-interrupt-thread job))
               ;; 0.8.0: a runtime without interrupt (plain sh); name the job's own connection
               (repl:repl-not-supported (e)
                 (error (capability-missing "job-cancel" e (job-connection job)))))
             (format nil "Interrupt sent to job ~A; it reports the debugger state or an aborted result (job-status / job-wait).~%"
                     (job-id job))))))
