(in-package #:lisp-mcp)

;;; Tool registry

(defun job-connection-of (args)
  "→ (values connection thread) the call ARGS will run on, NIL when unknown yet
(the handler then signals why)."
  (let ((channel (arg-string args "channel")))
    (cond (channel
           (let ((ch (bt2:with-lock-held ((state-lock *state*))
                       (gethash channel (state-channels *state*)))))
             (and ch (values (repl:repl-channel-connection ch) (repl:repl-channel-thread ch)))))
          (t (let ((name (bt2:with-lock-held ((state-lock *state*))
                           (or (arg-string args "connection") (state-default-connection *state*)))))
               (and name (values (if (saved-entry name)
                                     ;; #220: started before the job, which is on its connection; an
                                     ;; image that does not start: the handler says so
                                     (ignore-errors (find-connection name))
                                     (connection-named name))
                                 nil)))))))

(defun capability-missing (tool condition conn)
  "A CAPABILITY-MISSING for TOOL from CONDITION (a REPL:REPL-NOT-SUPPORTED) on
CONN (or NIL): it names the capability and lists what CONN offers."
  (let* ((operation (repl:repl-not-supported-operation condition))
         (capability (if (member operation (repl:known-capabilities))
                         operation
                         (repl:operation-capability operation))))
    (make-condition 'capability-missing
                    :tool tool :operation operation :capability capability :cause condition
                    :connection (and conn (registered-name conn))
                    :language (and conn (connection-language conn))
                    :offered (and conn (repl:repl-capabilities conn)))))

;;; #139: SBCL cannot recover from heap exhaustion inside GC ("Heap exhausted,
;;; game over"), so one call that conses past the heap ended the server and
;;; every session's images. The guard stops calls before that: after a GC that
;;; leaves the heap above *HEAP-LIMIT-FRACTION*, each running tool call is
;;; interrupted with HEAP-LIMIT-REACHED, which CAPABILITY-HANDLER turns into a
;;; RESOURCE-EXHAUSTED tool error; unwinding the call frees what it held.

(defparameter *heap-limit-fraction* 1/2
  "Running tool calls stop when the heap in use after a GC is above this
fraction of the dynamic space (#139): the rest is room for the copying GC and
for what a fast call conses before the guard runs. #192: at 3/4 a GC that had
to copy most of what lives still ran out. NIL or 0: no guard.")

(define-condition heap-limit-reached (storage-condition)
  ((usage :initarg :usage :reader heap-limit-usage)
   (limit :initarg :limit :reader heap-limit-limit))
  (:report (lambda (c s)
             (format s "the heap held ~D MB after a GC, over the ~D MB limit (*heap-limit-fraction*); the call was stopped to keep the server up"
                     (round (heap-limit-usage c) (expt 2 20)) (round (heap-limit-limit c) (expt 2 20)))))
  (:documentation "#139: signalled in a running tool call when the heap is nearly full."))

(defvar *running-calls* (make-hash-table :test #'eq)
  "Threads running a tool call → their call depth (CAPABILITY-HANDLER).
Under *RUNNING-CALLS-LOCK*, with interrupts off.")

(defvar *running-calls-lock* (bt2:make-lock :name "lisp-mcp running calls"))

(defvar *call-stop* nil
  "Inside a tool call: a cons whose car becomes true once HEAP-GUARD stopped it.")

(defun call-as-running-call (function)
  "Call FUNCTION with the current thread counted as running a tool call. The
count changes with interrupts off, so HEAP-GUARD's interrupt cannot leave it
half done."
  (let ((thread (bt2:current-thread))
        (*call-stop* (list nil)))
    (flet ((count-call (delta)
             (bt2:with-lock-held (*running-calls-lock*)
               (if (plusp (incf (gethash thread *running-calls* 0) delta))
                   t
                   (remhash thread *running-calls*)))))
      #+sbcl
      (sb-sys:without-interrupts
       (count-call 1)
       (unwind-protect (sb-sys:with-local-interrupts (funcall function))
         (count-call -1)))
      #-sbcl
      (progn (count-call 1)
        (unwind-protect (funcall function) (count-call -1))))))

(defun heap-guard ()
  "After-GC hook (#139): interrupt every running tool call with
HEAP-LIMIT-REACHED when the heap is above *HEAP-LIMIT-FRACTION* of its size."
  #+sbcl
  (let ((fraction *heap-limit-fraction*))
    (when (and fraction (plusp fraction))
      (let ((usage (sb-kernel:dynamic-usage))
            (limit (floor (* fraction (sb-ext:dynamic-space-size)))))
        (when (> usage limit)
          (let ((threads (remove (bt2:current-thread)
                                 (bt2:with-lock-held (*running-calls-lock*)
                                   (alexandria:hash-table-keys *running-calls*)))))
            (dolist (thread threads)
              (handler-case
                  (bt2:interrupt-thread
                   thread (lambda ()
                            ;; once per call: not again while it unwinds,
                            ;; nothing once it ended
                            (let ((stop *call-stop*))
                              (when (and stop (not (car stop)))
                                (setf (car stop) t)
                                (error 'heap-limit-reached :usage usage :limit limit)))))
                (error () nil)))
            (when threads
              (server-log "heap guard: ~D MB in use after a GC, limit ~D MB; stopped ~D running call~:P"
                          (round usage (expt 2 20)) (round limit (expt 2 20)) (length threads))))))))
  nil)

#+sbcl (pushnew 'heap-guard sb-ext:*after-gc-hooks*)

(defun capability-handler (tool handler)
  "HANDLER for TOOL; a REPL:REPL-NOT-SUPPORTED from the protocol (the
connection's runtime cannot do it) is signalled as a CAPABILITY-MISSING.
A REPL:REPL-CONNECTION-ERROR first marks dead the connections it left
closed (NOTE-LOST-CONNECTIONS, #66), then goes on. #82: a STORAGE-CONDITION
(stack or heap exhausted) is no ERROR, so no handler on the way out takes
it and it ended the server: it becomes a RESOURCE-EXHAUSTED tool error.
#139: the call counts as running for HEAP-GUARD."
  (lambda (args)
    (handler-bind ((repl:repl-connection-error
                     (lambda (e) (note-lost-connections (princ-to-string e)))))
      (handler-case (call-as-running-call (lambda () (funcall handler args)))
        (repl:repl-not-supported (e)
          (error (capability-missing tool e (job-connection-of args))))
        (storage-condition (c)
          (error 'resource-exhausted :tool tool :cause c))))))

(defmacro define-tool (name (args-var &key description (kind :read) group needs lisp-only image-needs
                                        job-timeout unbounded verbose)
                       schema &body body)
  "Register tool NAME of tool GROUP (a keyword of *TOOL-GROUPS*). KIND is :READ
(readOnlyHint) or :WRITE (no annotations: the defaults, readOnlyHint false and
destructiveHint true, say it).
NEEDS (0.14.0) lists the repl-protocol functions, or capability keywords, the
tool calls on a connection; LISP-ONLY says only a Common Lisp image can run
it; IMAGE-NEEDS (0.25.0) lists the image features it needs (keywords of
*IMAGE-FEATURE-WORDS*). A tool with none of them is listed whatever is
connected (see visibility.lisp).
JOB-TIMEOUT: seconds (the timeout argument's default) before a call continues
as a job. UNBOUNDED: results are never cut and stored. VERBOSE: the tool has a
verbose form (the verbose argument).
BODY runs with ARGS-VAR bound to the JSON arguments object and returns text,
or (0.32.0, #151) (values text blocks): BLOCKS, a list of MCP content blocks
(mcp:json-object), follow the text block. Output limits cut the text only; a
call that continues as a job keeps its text only.
A REPL:REPL-NOT-SUPPORTED from BODY becomes a CAPABILITY-MISSING (CAPABILITY-HANDLER)."
  (unless (member group *tool-groups*)
    (error "Tool ~A: :group ~S is none of ~S" name group *tool-groups*))
  `(progn
     (setf *tools*
           (cons (make-tool-definition
                  :name ,name :description ,description :schema ,schema
                  :annotations ,(if (eq kind :read) '(mcp:json-object "readOnlyHint" t) nil)
                  :handler (capability-handler
                            ,name (lambda (,args-var) (declare (ignorable ,args-var)) ,@body))
                  :group ,group :needs ',needs :lisp-only ,(and lisp-only t) :image-needs ',image-needs
                  :job-timeout ,job-timeout :unbounded ,(and unbounded t) :verbose ,(and verbose t))
                 (remove ,name *tools* :key #'tool-def-name :test #'string=)))
     ,name))

;; Common arguments carry no description: the server instructions explain
;; them, and the locator syntax, once.
(defparameter +path+ '("path" "string" nil :required t))
(defparameter +locator+ '("locator" "string" nil :required t))

(defun read-project-file (path &key (access :write))
  "PATH (relative to the root, or absolute inside it) read and parsed, cached →
(values parsed-source relative-name). #172: ACCESS :READ (the read tools) also
takes an absolute path in a read root (RESOLVE-PROJECT-PATH). Signals
PATH-OUTSIDE-ROOT, or BAD-ARGUMENT for a missing file."
  (let ((file (resolve-project-path path :access access)))
    (values (cached-source file) (relative-name file))))

(defun edit-distance (a b)
  "Levenshtein distance between strings A and B, case-insensitive."
  (let ((row (coerce (alexandria:iota (1+ (length b))) 'simple-vector)))
    (loop for i from 1 to (length a)
          do (let ((diagonal (svref row 0)))
               (setf (svref row 0) i)
               (loop for j from 1 to (length b)
                     do (let ((above (svref row j)))
                          (setf (svref row j)
                                (min (1+ above) (1+ (svref row (1- j)))
                                     (+ diagonal (if (char-equal (char a (1- i)) (char b (1- j))) 0 1))))
                          (setf diagonal above)))))
    (svref row (length b))))

(defun near-definitions (parsed name)
  "Outline entries whose name equals, contains or is contained in NAME, or is
a typo away from it (edit distance up to a third of its length, at most 3)."
  (remove-if-not (lambda (e)
                   (let ((other (princ-to-string (src:outline-entry-name e))))
                     (or (string-equal name other)
                         (search name other :test #'char-equal)
                         (and (> (length other) 2) (search other name :test #'char-equal))
                         (<= (edit-distance name other) (min 3 (floor (length name) 3))))))
                 (src:outline parsed)))

(defun locator-miss-hint (parsed locator &optional condition)
  "What to try after LOCATOR (parsed form) found nothing in PARSED, so the
next call can succeed without another read. CONDITION, a LOCATOR-NOT-FOUND,
names how far a pattern matched or the selector step that failed, and the
close matches."
  (let ((text (src:parsed-source-text parsed))
        (close (and condition (src:locator-not-found-close condition))))
    (flet ((node-line (node)
             (format nil "~A, line ~D" (located-string node) (src:offset-line-column text (src:node-start node)))))
      (flet ((close-text ()
               (format nil "~:[source-outline shows the file's forms.~;Close matches:~:*~{~%  ~A~}~]"
                       (mapcar #'node-line close))))
        (case (first locator)
          (:definition
           (let ((near (near-definitions parsed (third locator)))
                 (all (src:outline parsed)))
             (flet ((entry-lines (entries)
                      (mapcar (lambda (e) (node-line (src:outline-entry-node e)))
                              (subseq entries 0 (min 10 (length entries))))))
               (cond (near (format nil "Close matches:~{~%  ~A~}" (entry-lines near)))
                     (all (format nil "No definition named like that. The file defines ~D form~:P, e.g.:~{~%  ~A~}"
                                  (length all) (entry-lines all)))
                     (t "The file has no definitions.")))))
          (:pattern
           (let ((detail (and condition (src:locator-not-found-detail condition))))
             (format nil "~@[~A. ~]~A"
                     (and detail (concatenate 'string (string-upcase (subseq detail 0 1)) (subseq detail 1)))
                     (close-text))))
          (:select
           (let ((step (and condition (src:locator-not-found-step condition))))
             (format nil "~@[Step ~A found nothing. ~]~A"
                     (and step (format nil "~D (~A)" step (getf (cddr (nth step locator)) :text)))
                     (close-text))))
          (:either (locator-miss-hint parsed (third locator) condition))
          (:path (format nil "The file has ~D top-level form~:P (path:0 to path:~D); source-outline shows their paths."
                         (length (src:parsed-source-forms parsed)) (1- (length (src:parsed-source-forms parsed)))))
          (:line (format nil "The file has ~D line~:P." (src:line-count text)))
          (:comment (format nil "No comment on its own lines starts line ~D. source-outline lists the top-level comment blocks (comment:N)."
                            (second locator)))
          (:hash "No top-level form has that hash; the file may have changed. source-outline gives current paths.")
          (t "source-outline lists the file's forms."))))))

(defun ensure-project-indentation (&optional pathname)
  "Learn the &body macros (roles, wrappers) of PATHNAME's repository (the
root's without PATHNAME) unless no macro or package form changed since:
selectors, definition locators and outlines use them. #91: the index reads
only the changed files, and learning only the kept macro heads. #213: waits
*PROJECT-SECONDS* at most. → NIL, or why macros may be missing: the index is
not ready, and only what was learned before, or PATHNAME's own macros, is known."
  (let ((directory (if pathname (project-directory pathname) (state-root *state*))))
    (multiple-value-bind (done running) (await-index directory *project-seconds* :nested nil)
      (cond (done
             (unless (indentation-current-p directory)
               (prepare-indentation (indentation-sources (build-entries done)) directory))
             (and (plusp (build-left done)) (build-stopped done)))
            (t
             (prepare-indentation (and pathname (probe-file pathname)
                                       (handler-case (list (cached-source pathname)) (error () '())))
                                  directory t)
             (build-note running))))))

(defun call-with-locator (parsed locator function)
  "Call FUNCTION with LOCATOR (a string) parsed; its locator conditions become
BAD-ARGUMENTs that list close matches or candidates with their patterns. A
pattern or selector learns the project's &body macros first (roles); a miss
says when they are not all known yet (#213)."
  (let* ((parsed-locator (parse-locator locator))
         (missing (and (member (first parsed-locator) '(:pattern :select :either :definition))
                       (ensure-project-indentation (src:parsed-source-path parsed)))))
    (handler-bind ((src:locator-not-found
                     (lambda (c)
                       (bad-argument "No form matches locator ~S. ~A~@[ (Note: ~A; the @body of macros in other files is not known yet.)~]"
                                     locator (locator-miss-hint parsed (src:locator-error-locator c) c) missing)))
                   (src:ambiguous-locator
                     (lambda (c)
                       (bad-argument "Locator ~S matches ~D forms; pick one with (:nth N …) or (:near LINE …), or use one of:~{~%  ~A~}"
                                     (let ((l (src:locator-error-locator c)))
                                       (if (and (consp l) (eq (first l) :pattern))
                                           (src:render-pattern (second l))
                                           locator))
                                     (length (src:ambiguous-locator-candidates c))
                                     (mapcar #'located-string (src:ambiguous-locator-candidates c))))))
      (funcall function parsed-locator))))

(defun locate-in (parsed locator)
  "The node LOCATOR (a string) names in PARSED; a miss or an ambiguity is a
BAD-ARGUMENT that lists what to use instead."
  (call-with-locator parsed locator (lambda (parsed-locator) (src:locate parsed parsed-locator))))

(defparameter *project-read-limit* (* 48 1024 1024)
  "#137: most bytes of source one project scan reads. A parsed file takes
about 25 times its size in the heap; the files past the limit are left out
with a note. The largest repositories in use (CCL, SBCL) stay under it.")

(defparameter *project-heap-fraction* 4/10
  "#137: a project scan reads another file only while the heap in use is
under this fraction of the dynamic space (checked again after a full GC).
Under *HEAP-LIMIT-FRACTION*, so a scan ends itself, with what it has, before
the guard stops every running call (#192).")

(defun heap-headroom-p ()
  "True while the heap in use is under *PROJECT-HEAP-FRACTION* of the heap's
limit, after a full GC when it is not. A Lisp whose heap has no limit to
measure against (Miser's grows; any Lisp not listed here) has room unless the
fraction is 0, which no usage is under."
  #+sbcl
  (flet ((under () (< (sb-kernel:dynamic-usage) (* *project-heap-fraction* (sb-ext:dynamic-space-size)))))
    (or (under) (progn (sb-ext:gc :full t) (under))))
  #-sbcl (plusp *project-heap-fraction*))

(defun make-read-budget ()
  "#137: a function of a project file, true while one scan may still read it:
at most *PROJECT-READ-LIMIT* bytes of source in all, and only while the heap
has room. Once it refuses it keeps refusing. Second value: why not."
  (let ((bytes 0) (refused nil))
    (lambda (file)
      (let ((size (or (nth-value 1 (path-stat file)) 0)))
        (cond (refused (values nil refused))
              ((> (+ bytes size) *project-read-limit*)
               (values nil (setf refused (if (< *project-read-limit* 1048576)
                                             (format nil "not read: project read limit (~D bytes of source) reached" *project-read-limit*)
                                             (format nil "not read: project read limit (~D MB of source) reached" (ceiling *project-read-limit* 1048576))))))
              ((not (heap-headroom-p))
               (values nil (setf refused "not read: the server's heap is nearly full")))
              (t (incf bytes size) t))))))

(defun project-sources (&key (progress-message "Reading") (directory (state-root *state*)) (nested t))
  "Parsed sources of every project file under DIRECTORY (default the root;
PROJECT-DIRECTORY gives a file's repository; NESTED as for PROJECT-FILES). One
that vanished since the listing or cannot be read is left out (and dropped from
the cache), so it cannot fail a call on another file; cached files no longer
listed are dropped (#82). #137: the files past the read budget
(MAKE-READ-BUDGET) are left out too, so a root without repositories (a home
directory) cannot exhaust the heap. Second value: ((relative-name . reason) ...)
for those."
  (multiple-value-bind (files all) (project-files :directory directory :nested nested)
    (let ((skipped '())
          (budget (make-read-budget)))
      (when all (prune-cache directory (mapcar #'namestring files)))
      (values (remove nil (call-with-progress
                           files progress-message
                           (lambda (file)
                             (multiple-value-bind (ok why) (funcall budget file)
                               (if (not ok)
                                   (progn (push (cons (relative-name file) why) skipped) nil)
                                   (handler-case (cached-source file)
                                     (error (e)
                                       (forget-source file)
                                       (push (cons (relative-name file)
                                                   (if (probe-file file)
                                                       (substitute #\Space #\Newline (princ-to-string e))
                                                       "deleted"))
                                             skipped)
                                       nil)))))))
              (nreverse skipped)))))

(defun skipped-note (skipped)
  "A note naming the project files PROJECT-SOURCES left out, or \"\"."
  (if (null skipped)
      ""
      (format nil "(skipped ~D project file~:P that could not be read or were past the read limit:~{~%  ~A~})~%"
              (length skipped)
              (loop for (name . reason) in (subseq skipped 0 (min 5 (length skipped)))
                    collect (format nil "~A: ~A" name
                                    (if (> (length reason) 160) (format nil "~A~A" (subseq reason 0 160) (code-char 8230)) reason))))))

(defun search-entries (root gate)
  "#213: → (values entries skipped left why) of the files under ROOT, as
INDEX-SCOPE. Waits for the index three quarters of *SEARCH-SECONDS*, then takes
the files it knows; WHY says how far it is."
  (multiple-value-bind (done running) (await-index root (* 3/4 *search-seconds*))
    (if done
        (values (build-entries done) (build-skipped done) (build-left done) (build-stopped done))
        (multiple-value-bind (entries skipped left) (index-scope root :keep nil :read nil :gate gate)
          (values entries skipped (max 1 left) (build-note running))))))

(defun partial-note (gate left &optional building)
  "#192: what a search says when GATE stopped it with LEFT files to go, or \"\".
#213: BUILDING: why the index does not know all files (BUILD-NOTE), or NIL."
  (if (plusp left)
      (format nil "PARTIAL: ~{~A~^; ~}; ~D file~:P not searched. Search a narrower root, or call again (indexed files are not read again).~%"
              (or (remove nil (list building (funcall gate))) '("files are missing")) left)
      ""))

(defun search-root (name line-function)
  "#192: search the session root for NAME (upcased) one file at a time.
LINE-FUNCTION takes the package model and a parsed source and returns the text
of its hits, a list of lines; it must not return the source or its nodes.
→ (values lines model note file-count); NOTE names the files left out."
  (let ((gate (make-search-gate)) (root (state-root *state*)))
    (multiple-value-bind (entries skipped left building) (search-entries root gate)
      (let ((model (scope-package-model entries root :keep (zerop left)))
            (lines '()))
        (multiple-value-bind (missed unread)
            (map-sources-naming (lambda (source)
                                  (setf lines (revappend (funcall line-function model source) lines)))
                                entries name gate)
          (values (nreverse lines) model
                  (concatenate 'string (partial-note gate (+ left unread) building)
                               (skipped-note (append skipped missed)))
                  (length entries)))))))


;;; Source tools (read only)

(defparameter +live+ '("live" "boolean" nil))
(defparameter +live-connection+ '("connection" "string" nil))

(defun live-connection (args)
  "The Lisp image to ask when live=true, or NIL: there is no connection, or it
is not a Lisp image (0.8.0: the live answers are Lisp forms and symbols)."
  (when (arg-bool args "live")
    (handler-case (let ((conn (find-connection (arg-string args "connection"))))
                    (and (lisp-connection-p conn) conn))
      ((or no-connection unknown-connection) () nil))))

(defun image-defined-flags (conn parsed entries)
  "For each outline entry, T / NIL whether the image defines its name (as a
function, variable or class), or :UNKNOWN. One round trip; only FIND-SYMBOL is
used, so nothing is interned."
  (let* ((probes (loop for e in entries
                       for name = (src:outline-entry-name e)
                       for kind = (src:outline-entry-kind e)
                       collect (cond ((not (and (stringp name) (not (find #\Space name)))) nil)
                                     ((member kind '("in-package") :test #'string-equal) nil)
                                     ((member kind '("defpackage" "define-package") :test #'string-equal)
                                      (list :package (string-upcase name)))
                                     (t (list :symbol (string-upcase name)
                                              (src:package-at parsed (src:node-start (src:outline-entry-node e))))))))
         (form (format nil "(cl:list ~{~A~^ ~})"
                       (loop for p in probes
                             collect (case (first p)
                                       (:package (format nil "(cl:if (cl:find-package ~A) 1 0)" (repl:wire-form-string (second p))))
                                       (:symbol
                                        (format nil "(cl:let* ((p (cl:find-package ~A)) (s (cl:and p (cl:find-symbol ~A p)))) (cl:if (cl:and s (cl:or (cl:fboundp s) (cl:boundp s) (cl:find-class s cl:nil))) 1 0))"
                                                (repl:wire-form-string (third p)) (repl:wire-form-string (second p))))
                                       (t "2")))))
         (result (repl:repl-eval conn form)))
    (if (and (typep result 'repl:eval-result) (eval-result-values-p result))
        (let ((digits (remove-if-not #'digit-char-p (first (repl:eval-result-values result)))))
          (loop for i from 0 below (length entries)
                collect (if (< i (length digits))
                            (case (char digits i) (#\1 t) (#\0 nil) (t :unknown))
                            :unknown)))
        (make-list (length entries) :initial-element :unknown))))

(defun eval-result-values-p (result)
  (and (not (repl:eval-result-aborted-p result)) (repl:eval-result-values result)))

(define-tool "source-outline"
    (args :description "Definitions in a file: kind, name, lambda list, line, path. live=true marks loaded ones." :group :source)
    (input-schema +path+ +live+ +live-connection+)
  (multiple-value-bind (parsed name) (read-project-file (require-arg args "path") :access :read)
    (ensure-project-indentation (src:parsed-source-path parsed))
    (let ((conn (live-connection args)))
      (cond (conn
             (let ((entries (src:outline parsed)))
               (render-outline parsed name :marks (image-defined-flags conn parsed entries))))
            ((arg-bool args "live")
             (concatenate 'string (render-outline parsed name) (format nil "(live: no connection)~%")))
            (t (render-outline parsed name))))))

(define-tool "source-read"
    (args :description "One form's text (by locator) and the file hash. No locator: the outline." :group :source)
    (input-schema +path+ (append (butlast +locator+ 2) '(:required nil)))
  (multiple-value-bind (parsed name) (read-project-file (require-arg args "path") :access :read)
    (let ((locator (arg-string args "locator")))
      (if locator
          (render-node parsed name (locate-in parsed locator))
          (render-outline parsed name)))))

(define-tool "source-check"
    (args :description "Read-check and lint a file, never evaluating it: reader errors, imbalances with fixes, lint." :group :source)
    (input-schema +path+
                  '("rules" "string" "Lint rules, comma list (default all; none)"))
  (multiple-value-bind (parsed name) (read-project-file (require-arg args "path") :access :read)
    (let* ((rules-arg (arg-string args "rules"))
           (rules (cond ((null rules-arg) src:*lint-rules*)
                        ((string-equal rules-arg "none") '())
                        (t (loop for r in (uiop:split-string rules-arg :separator ",")
                                 for name = (string-trim " " r)
                                 for rule = (find name src:*lint-rules* :key #'symbol-name :test #'string-equal)
                                 unless rule do (bad-argument "Unknown rule ~A" name)
                                 collect rule))))
           (skipped '())
           (model (and rules (multiple-value-bind (sources missed) (project-sources :directory (project-directory (src:parsed-source-path parsed)) :nested nil)
                               (setf skipped missed)
                               (project-model sources)))))
      (concatenate 'string
                   (render-diagnostics parsed name :lint (and rules (src:lint parsed :rules rules :model model)))
                   (skipped-note skipped)))))

(defun symbol-args (args)
  (let ((symbol (require-arg args "symbol")))
    (let ((colon (position #\: symbol)))
      (if colon
          (values (subseq symbol 0 colon) (string-left-trim ":" (subseq symbol colon)))
          (values (or (arg-string args "package") "COMMON-LISP-USER") symbol)))))

(defparameter +symbol+ '("symbol" "string" nil :required t))
(defparameter +package+ '("package" "string" nil))

;; 0.8.0: what package is for a Lisp image, for any runtime (module, directory …)
(defparameter +context+ '("context" "string" nil))

(defun live-section (args title function)
  "Text for a live=true section: FUNCTION's result from the connection, or a note."
  (if (not (arg-bool args "live"))
      ""
      (let ((conn (live-connection args)))
        (if conn
            (format nil "[image] ~A:~%~A" title (funcall function conn))
            (format nil "[image] no connection~%")))))

(defun qualified (package name) (format nil "~A::~A" package name))

(defun display-symbol (model package name)
  "PACKAGE:NAME when the package exports NAME, else PACKAGE::NAME."
  (let ((package (src:canonical-package-name model (string-upcase package)))
        (name (string-upcase name)))
    (format nil "~A~:[::~;:~]~A" package (src:package-exports-p model package name) name)))

(define-tool "source-find-definitions"
    (args :description "Where a symbol is defined, resolved through defpackage." :group :source)
    (input-schema +symbol+ +package+ +live+ +live-connection+)
  (multiple-value-bind (package name) (symbol-args args)
    ;; #91: the index names the files that can define it
    (multiple-value-bind (lines model note files)
        (search-root (string-upcase name)
                     (lambda (model source)
                       (loop for (ps . entry) in (src:find-definitions model package name :sources (list source))
                             for node = (src:outline-entry-node entry)
                             collect (format nil "~A:~A ~A ~A [~A]~%" (relative-name (src:parsed-source-path ps))
                                             (position-string ps (src:node-start node))
                                             (src:outline-entry-kind entry) (src:outline-entry-name entry)
                                             (path-and-selector node (src:outline-entry-kind entry) (src:outline-entry-name entry))))))
      (concatenate
       'string
       (if lines
           (with-text (s) (dolist (line lines) (write-string line s)))
           (format nil "No static definition of ~A in ~D files~%" (display-symbol model package name) files))
       note
       (live-section args "definitions"
                     (lambda (conn) (render-xrefs (repl:repl-find-definitions conn (qualified package name)))))))))

(define-tool "source-find-references"
    (args :description "References to a symbol, defpackage designators included." :group :source)
    (input-schema +symbol+ +package+ +live+ +live-connection+)
  (multiple-value-bind (package name) (symbol-args args)
    ;; #91: the index names the files that can refer to it
    (multiple-value-bind (lines model note)
        (search-root (string-upcase name)
                     (lambda (model source)
                       (loop for (ps . node) in (src:find-references model package name :sources (list source))
                             collect (format nil "  ~A:~A ~A~@[  ~A~]~%" (relative-name (src:parsed-source-path ps))
                                             (position-string ps (src:node-start node)) (src:node-text node)
                                             ;; an operator: the call's selector
                                             (pattern-text (let ((parent (src:node-parent node)))
                                                             (if (and parent (eq (src:node-kind parent) :list)
                                                                      (eq node (first (src:node-forms parent))))
                                                                 parent
                                                                 node)))))))
      (concatenate
       'string
       (with-text (s)
         (format s "~D reference~:P to ~A~%" (length lines) (display-symbol model package name))
         (dolist (line lines) (write-string line s)))
       note
       (live-section args "who-calls"
                     (lambda (conn) (render-xrefs (repl:repl-xref conn :calls (qualified package name)))))
       (live-section args "who-references"
                     (lambda (conn) (render-xrefs (repl:repl-xref conn :references (qualified package name)))))))))

(define-tool "source-packages"
    (args :description "Packages the project defines: nicknames, uses, exports, location." :group :source)
    (input-schema)
  ;; #91: from the package forms the index keeps
  (let ((gate (make-search-gate)) (root (state-root *state*)))
    (multiple-value-bind (entries skipped left building) (search-entries root gate)
      (declare (ignore skipped))
      (let ((packages (src:package-model-packages (scope-package-model entries root :keep (zerop left)))))
        (concatenate
         'string
         (if (null packages)
             (format nil "No package definitions in ~D files~%" (length entries))
             (with-text (s)
               (dolist (p packages)
                 (let ((ps (src:package-info-source p)) (node (src:package-info-node p)))
                   (format s "~A~@[ (nicknames ~{~A~^ ~})~]~@[  ~A~]~%  use ~{~A~^ ~}; ~D export~:P~@[; local nicknames ~{~A~^ ~}~]~%"
                           (src:package-info-name p) (src:package-info-nicknames p)
                           (and ps node (format nil "~A:~A" (relative-name (src:parsed-source-path ps))
                                                (position-string ps (src:node-start node))))
                           (src:package-info-use p) (length (src:package-info-exports p))
                           (loop for (nick . target) in (src:package-info-local-nicknames p)
                                 collect (format nil "~A=~A" nick target)))))))
         (partial-note gate left building))))))
