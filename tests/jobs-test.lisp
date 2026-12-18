(in-package #:lisp-mcp/tests)

(deftest tool-descriptions-are-short
  ;; 0.14.0: the whole catalog, not what a server with no connection lists
  (let ((lisp-mcp::*tool-list* :all))
    (with-project (root)
      (let ((tools (mcp:list-tools *server*)))
        (ok (> (length tools) 50))
        (dolist (tool tools)
          (ok (<= (length (mcp:mcp-tool-description tool)) 120)
              (format nil "~A: ~D chars" (mcp:mcp-tool-name tool) (length (mcp:mcp-tool-description tool))))))
      ;; 0.10.0: the edit op table moved here from seven tool schemas
      ;; 0.11.0: patterns
      ;; 0.14.0: +43, tools show once a connection can run them
      (ok (< (length (mcp:mcp-server-instructions *server*)) 2650)))))

(deftest job-arguments-key
  (let ((a (mcp:json-object "code" "(f)" "timeout" 5 "package" "X"))
        (b (mcp:json-object "package" "X" "code" "(f)" "verbose" t)))
    (ok (string= (lisp-mcp::job-arguments-key "repl-eval" a) (lisp-mcp::job-arguments-key "repl-eval" b)))
    (ok (string/= (lisp-mcp::job-arguments-key "repl-eval" a)
                  (lisp-mcp::job-arguments-key "repl-compile" a)))))

(deftest job-errors-reach-the-caller
  ;; the worker transfers the error: the call fails as a direct call would
  (with-project (root)
    (multiple-value-bind (text error) (call "repl-eval" "code" "1")
      (ok error)
      (ok (search "No live image" text)))
    (ok (search "No jobs" (call "job-list")))
    (multiple-value-bind (text error) (call "job-status" "id" "j99")
      (ok error)
      (ok (search "No job" text)))))

(defun job-id-in (text)
  (let ((p (search "as job " text)))
    (and p (subseq text (+ p 7) (position #\Space text :start (+ p 7))))))

(deftest long-calls-become-jobs
  (with-project (root)
    (call "repl-spawn")
    (unwind-protect
         (collecting-notifications (sent)
           (let* ((text (call "repl-eval" "code" "(progn (sleep 4) :slept)" "timeout" 1))
                  (id (job-id-in text)))
             (ok (search "Still running as job" text))
             (ok id)
             (dispatch "resources/subscribe" "uri" (format nil "lisp-job://~A" id))
             ;; the same call again does not start a second copy
             (ok (equal id (job-id-in (call "repl-eval" "code" "(progn (sleep 4) :slept)"))))
             ;; other work proceeds while the job runs
             (ok (search "=> 3" (call "repl-eval" "code" "(+ 1 2)")))
             (ok (search "running" (call "job-list")))
             (let ((done (call "job-wait" "id" id "timeout" 30)))
               (ok (search "done" done))
               (ok (search ":SLEPT" done)))
             (ok (search ":SLEPT" (call "job-status" "id" id)))
             (ok (not (find "notifications/message" sent :key #'car :test #'string=))
                 "#117: no log message for a client that did not send logging/setLevel")
             (ok (find-if (lambda (n) (and (string= (car n) "notifications/resources/updated")
                                           (equal (format nil "lisp-job://~A" id) (gethash "uri" (cdr n)))))
                          sent)
                 "#117: a subscriber to lisp-job://jN is told when it ends")
             (ok (search ":SLEPT" (resource-text (format nil "lisp-job://~A" id)))))
           ;; a fast call is not a job
           (call "repl-eval" "code" "(+ 2 2)")
           (ok (not (search "(+ 2 2)" (call "job-list"))))
           ;; cancel: the evaluation is interrupted and the job reports the debugger
           (let ((id (job-id-in (call "repl-eval" "code" "(sleep 60)" "timeout" 1))))
             (ok id)
             (ok (search "Interrupt sent" (call "job-cancel" "id" id)))
             (ok (search "DEBUGGER" (call "job-wait" "id" id "timeout" 30)))
             (call "debug-invoke-restart" "restart" 0)))
      (call "repl-disconnect"))))
