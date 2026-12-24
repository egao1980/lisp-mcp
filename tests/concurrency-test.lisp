(in-package #:lisp-mcp/tests)

;;; #90: tool calls run at once (mcp-backend-stdio 0.4.0 serves each request on
;;; a thread of its own). Against MAIN in a child Lisp over stdio, as a client
;;; sees it: edits of one file all land, find-* answers during edits, a slow
;;; repl call does not hold source-read.

(defun call-on-threads (thunks)
  "Run THUNKS at once, each on a thread of its own. → their values, in order."
  (let* ((results (make-array (length thunks) :initial-element nil))
         (threads (loop for thunk in thunks
                        for i from 0
                        collect (let ((thunk thunk) (i i))
                                  (bt2:make-thread (lambda () (setf (aref results i) (funcall thunk)))
                                                   :name (format nil "lisp-mcp test call ~D" i))))))
    (mapc #'bt2:join-thread threads)
    (coerce results 'list)))

(defun timed (caller tool &rest kvs)
  "CALLER's answer to TOOL. → (text error-p seconds); a signalled error is an answer too."
  (let ((start (get-internal-real-time)))
    (multiple-value-bind (text error)
        (handler-case (apply caller tool kvs)
          (error (e) (values (princ-to-string e) t)))
      (list text error (/ (- (get-internal-real-time) start) internal-time-units-per-second 1.0)))))

(defun call-stdio-server (command root function)
  "Start the stdio server COMMAND in ROOT, initialize it, and call FUNCTION with
a caller (tool &rest kvs) → (values text error-p). Prints the server's stderr
tail when FUNCTION does not return."
  (let* ((log (merge-pathnames "server-stderr.log" root))
         (client (mcp:mcp-connect :backend (mcp-backend-stdio:make-stdio-mcp-backend)
                                  :command command :directory root :error-output log
                                  :era :legacy :name "lisp-mcp-test"))
         (done nil))
    (unwind-protect
         (progn
           (mcp:mcp-initialize client)
           (multiple-value-prog1 (funcall function (client-caller client))
             (setf done t)))
      (mcp-backend-stdio:close-stdio-mcp-client client :timeout 10)
      (unless done
        (format t "~&    [server] stderr tail:~%~A~%" (log-tail log))))))

(defmacro with-child-server ((caller root) &body body)
  "BODY with CALLER bound to a caller of MAIN in a child Lisp, rooted at a fresh
project ROOT; skipped when this Lisp cannot start itself."
  (let ((command (gensym "COMMAND")))
    `(with-project (,root)
       (let ((,command (server-child-command ,root)))
         (if (null ,command)
             (skip "this Lisp cannot start itself (current-lisp-command)")
             (call-stdio-server ,command ,root (lambda (,caller) ,@body)))))))

(deftest concurrent-edits-of-one-file-over-stdio
  (with-child-server (caller root)
    (write-project-file root "src/demo.lisp" *demo*)
    (let* ((n 8)
           (results
             (call-on-threads
              (append
               (loop for i from 1 to n
                     collect (let ((i i))
                               (lambda ()
                                 (timed caller "edit" "path" "src/demo.lisp"
                                        "edits" (vector (mcp:json-object
                                                         "op" "insert" "locator" "defun frob" "where" "after"
                                                         "code" (format nil "(defun added-~D () ~D)" i i)))))))
               (loop repeat 3 collect (lambda () (timed caller "source-find-references" "symbol" "demo:frob")))
               (loop repeat 3 collect (lambda () (timed caller "source-find-definitions" "symbol" "demo:frob"))))))
           (text (alexandria:read-file-into-string (merge-pathnames "src/demo.lisp" root))))
      (loop for (out error) in (subseq results 0 n)
            for i from 1
            do (ok (and (not error) (search "insert \"defun frob\"" out))
                   ;; a request thread prints as the server does: no #A(…) for a base-string
                   (format nil "edit ~D answers: ~A" i (head-lines out))))
      (loop for i from 1 to n
            do (ok (search (format nil "(defun added-~D () ~D)" i i) text)
                   (format nil "added-~D is in the file: no edit lost" i)))
      (ok (search "(defun caller () (frob 2))" text) "the rest of the file is kept")
      (multiple-value-bind (check error) (funcall caller "source-check" "path" "src/demo.lisp")
        (ok (and (not error) (not (search "imbalance" check :test #'char-equal))) (head-lines check)))
      (loop for (out error) in (subseq results n)
            do (ok (and (not error) (search "frob" out :test #'char-equal))
                   (format nil "find-* during the edits: ~A" (head-lines out)))))))

(defun slow-call-latency (caller &key (sleep 5))
  "Through CALLER (a server with no image): spawn a Lisp image, then time a
source-read while a repl-eval of (sleep SLEEP) runs, and alone.
→ plist :spawn (text error seconds) :during (…) :alone (…) :slow (…)."
  (let* ((spawn (timed caller "repl-spawn"))
         (slow nil)
         (thread (bt2:make-thread (lambda () (setf slow (timed caller "repl-eval" "code" (format nil "(sleep ~D)" sleep))))
                                  :name "lisp-mcp test slow eval")))
    (unwind-protect
         (progn
           (sleep 1)
           (let ((during (timed caller "source-read" "path" "src/demo.lisp" "locator" "defun caller")))
             (bt2:join-thread thread)
             (list :spawn spawn :during during
                   :alone (timed caller "source-read" "path" "src/demo.lisp" "locator" "defun caller")
                   :slow slow)))
      (when (bt2:thread-alive-p thread) (bt2:join-thread thread))
      (funcall caller "repl-disconnect"))))

(deftest slow-repl-call-does-not-hold-source-read-over-stdio
  (with-child-server (caller root)
    (write-project-file root "src/demo.lisp" *demo*)
    (destructuring-bind (&key spawn during alone slow) (slow-call-latency caller :sleep 5)
      (format t "~&    [#90] source-read: ~,3F s during a 5 s repl-eval, ~,3F s alone; repl-eval took ~,3F s~%"
              (third during) (third alone) (third slow))
      (ok (not (second spawn)) (head-lines (first spawn)))
      (ok (and (not (second during)) (search "(defun caller () (frob 2))" (first during)))
          "source-read answers during the repl call")
      (ok (< (third during) 2) "and does not wait for it")
      (ok (and (not (second slow)) (>= (third slow) 5)) "the repl call runs to its end"))))

(defun inspector-handle-in (text)
  "The inspector handle named in TEXT ([inspector i3]), or NIL."
  (let ((at (search "[inspector " text)))
    (and at (subseq text (+ at 11) (position #\] text :start at)))))

(defun part-index-of (text needle)
  "Index n of the [value]{n} part of TEXT whose value shows NEEDLE."
  (let* ((at (search needle text :test #'char-equal))
         (brace (and at (search "]{" text :start2 at))))
    (and brace (parse-integer text :start (+ brace 2) :junk-allowed t))))

(defun inspect-walk (caller marker other rounds)
  "ROUNDS of inspect → inspect-part → inspect-back on (list :MARKER (vector
:MARKER-INNER)) through CALLER, each step with its handle. → descriptions of
the steps that showed a view not their own (OTHER's, or none)."
  (let ((inner (format nil "~A-INNER" marker))
        (bad '()))
    (flet ((check (step text want)
             (unless (and (search want text :test #'char-equal)
                          (not (search other text :test #'char-equal)))
               (push (format nil "~A: ~A" step (head-lines text)) bad))))
      (dotimes (i rounds (reverse bad))
        (let* ((root (funcall caller "inspect" "code" (format nil "(list :~A (vector :~A))" marker inner)))
               (handle (inspector-handle-in root))
               (index (part-index-of root inner)))
          (check "inspect" root marker)
          (if (not (and handle index))
              (push (format nil "no handle or part: ~A" (head-lines root)) bad)
              (dotimes (j 3)
                (check "inspect-part" (funcall caller "inspect-part" "inspector" handle "index" index) inner)
                (let ((back (funcall caller "inspect-back" "inspector" handle)))
                  (check "inspect-back" back marker)
                  (unless (search "CONS" back :test #'char-equal)
                    (push (format nil "inspect-back is not the list: ~A" (head-lines back)) bad))))))))))

(deftest inspect-sequences-of-two-clients-over-stdio
  ;; #109: two clients of one server walk the image's one inspector at once;
  ;; with their handles each sees only its own views
  (with-child-server (caller root)
    (let ((spawn (timed caller "repl-spawn")))
      (ok (not (second spawn)) (head-lines (first spawn)))
      (unwind-protect
           (destructuring-bind (alpha bravo)
               (call-on-threads (list (lambda () (inspect-walk caller "ALPHA" "BRAVO" 8))
                                      (lambda () (inspect-walk caller "BRAVO" "ALPHA" 8))))
             (ok (null alpha) (format nil "~{~A~^~%~}" alpha))
             (ok (null bravo) (format nil "~{~A~^~%~}" bravo))
             (multiple-value-bind (text error) (funcall caller "inspect-part" "inspector" "i999999" "index" 0)
               (ok (and error (search "inspect again" text)) "an unknown handle says what to do"))
             (let ((plain (funcall caller "inspect" "code" "(list :plain (vector :plain-inner))")))
               (ok (search "[inspector " plain) "inspect names its handle")
               (ok (search "PLAIN-INNER" (funcall caller "inspect-part" "index" (part-index-of plain "PLAIN-INNER"))
                           :test #'char-equal)
                   "calls without a handle act on the current view")
               (ok (search "CONS" (funcall caller "inspect-back") :test #'char-equal) "and go back on it")))
        (funcall caller "repl-disconnect")))))

;;; #104: CDP is serial (REPL-CONCURRENT-P false): repl-protocol 0.11 gives its
;;; calls one at a time. A debugger stop that comes while a call has the turn
;;; reaches the H4b connection hook on the reader thread (a bookkeeping
;;; reader there does not wait), is that call's result, and so frees the turn
;;; for the debug tools: nothing waits for a timeout.
(deftest node-hook-runs-while-a-call-has-the-turn
  (with-runtime ("node" "repl-backend-cdp" ("node") "backend" "node" '())
    (let* ((state lisp-mcp:*state*) (server *server*)
           (conn (lisp-mcp::find-connection nil state))
           (lock (bt2:make-lock)) (seen '()))
      (ok (not (repl-protocol:repl-concurrent-p conn)) "a CDP connection is serial")
      (setf (lisp-mcp::state-connection-hook state)
            (lambda (name kind data)
              (declare (ignore name data))
              ;; on the reader thread: a reader that never takes the turn answers
              (let ((stops (length (repl-protocol:repl-debugger-states conn))))
                (bt2:with-lock-held (lock) (push (list kind stops) seen)))))
      (unwind-protect
           (progn
             ;; a timer stops in the debugger while the slow call has the turn
             (rcall "node" "repl-eval" "code" "setTimeout(() => { null.x }, 500); 1")
             (destructuring-bind (slow (state-call restart))
                 (call-on-threads
                  (list (lambda ()
                          (let ((*server* server))
                            (timed 'call "repl-eval" "code" "await new Promise(r => setTimeout(() => r(7), 3000))"
                                   "timeout" 30)))
                        (lambda ()
                          (sleep 1.5)
                          (let ((*server* server))
                            (list (timed 'call "debug-state")
                                  (timed 'call "debug-invoke-restart" "restart" 0))))))
               (ok (search "DEBUGGER level 1" (first slow)) "the stop is the pending call's result")
               (ok (< (third slow) 10) (format nil "and gives the turn back (~,1F s)" (third slow)))
               (ok (search "TypeError" (first state-call)) "debug-state sees the stop")
               (ok (and (not (second restart)) (search "=> 7" (first restart)))
                   "the restart takes the turn and resumes the call")
               (ok (< (third restart) 10) (format nil "without waiting for a timeout (~,1F s)" (third restart)))
               (let ((events (bt2:with-lock-held (lock) (reverse seen))))
                 (ok (assoc :debug events) "the hook got :debug on the reader thread")
                 (ok (assoc :debug-return events) "and :debug-return"))))
        (setf (lisp-mcp::state-connection-hook state) nil)))))

(deftest connection-names-are-picked-under-the-lock
  ;; #90: spawns at once get names of their own
  (with-project (root)
    (let* ((names (call-on-threads
                   (loop repeat 8
                         collect (lambda ()
                                   (nth-value 1 (lisp-mcp::add-connection
                                                 nil (make-instance 'fake-connection :language :python
                                                                                     :capabilities '(:eval))
                                                 :prefix "py")))))))
      (ok (= 8 (length (remove-duplicates names :test #'string=))) (format nil "~{~A~^ ~}" names))
      (ok (= 8 (length (lisp-mcp::connections-snapshot)))))))

(deftest indentation-rebuilds-beside-readers
  ;; #125: a rebuild of the indentation table (a source call after a macro
  ;; changed) beside calls that read it: no unsafe hash-table use
  (with-project (root)
    (write-project-file root "src/demo.lisp" *demo*)
    (call "source-read" "path" "src/demo.lisp" "locator" "(defun frob ___)")
    (let* ((state (lisp-mcp::server-state *server*))
           (file (merge-pathnames "src/demo.lisp" root))
           (errors (call-on-threads
                    (loop for i below 8
                          collect (let ((i i))
                                    (lambda ()
                                      (let ((lisp-mcp::*state* state))
                                        (handler-case
                                            (dotimes (k 200)
                                              (if (evenp i)
                                                  (progn
                                                    (setf (lisp-mcp::cache-indentation-generation (lisp-mcp::state-cache)) nil)
                                                    (lisp-mcp::ensure-project-indentation file))
                                                  (lisp-source-protocol:operator-indentation "WITH-FOO")))
                                          (error (e) (princ-to-string e))))))))))
      (ok (every #'null errors) (format nil "~{~A~^; ~}" (remove nil errors))))))
