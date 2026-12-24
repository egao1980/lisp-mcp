(in-package #:lisp-mcp/agent/tests)

;;; Live images: repl-spawn starts ros +Q run with Swank or Slynk, as in
;;; lisp-mcp's own tests (swank / slynk are :ci :with roots).

(defparameter +seeded+
  "(defun seeded (x) (restart-case (error \"seeded bug ~a\" x) (return-default () :report \"Return 42\" 42)))")

(deftest-parametrize live-eval-debugger-restarts
    ((backend) :ids ("swank" "slynk") ("swank") ("slynk"))
  (with-tools (tools root) `(("demo.lisp" ,+demo+))
    (ok (has "common-lisp " (tool tools "repl-spawn" "backend" backend)))
    (let ((info (lisp-tools-connection-info tools)))
      ;; #46: the connection's own words, no text to parse
      (ok (eq :common-lisp (getf info :language)))
      (ok (stringp (getf info :implementation)))
      (ok (stringp (getf info :version)))
      (ok (getf info :spawned))
      (ok (consp (getf info :capabilities)))
      (ok (equal info (lisp-tools-connection-info tools (getf info :name)))))
    (ok (has "=> 3" (tool tools "repl-eval" "code" "(+ 1 2)")))
    (ok (has "ok" (tool tools "repl-compile" "path" "demo.lisp" "locator" "defun half")))
    (ok (has "=> 2" (tool tools "repl-eval" "code" "(half 4)")) "the compiled form is live")
    (ok (has "SEEDED" (tool tools "repl-eval" "code" +seeded+)))
    (let ((debug (tool tools "repl-eval" "code" "(seeded 1)")))
      (ok (has "DEBUGGER level 1" debug))
      (ok (has "RETURN-DEFAULT" debug)))
    (ok (equal '("restart:return-default") (resources tools "debug-invoke-restart" "restart" 0)))
    (ok (equal '("restart:abort") (resources tools "debug-invoke-restart" "restart" 1))
        "the *ABORT marker is dropped")
    (ok (equal '("*") (resources tools "debug-invoke-restart" "restart" 99)) "out of range")
    (ok (has "=> 42" (tool tools "debug-invoke-restart" "restart" 0)))
    (ok (has "Not in the debugger" (tool tools "debug-state")))
    (ok (equal '("*") (resources tools "debug-invoke-restart" "restart" 0)) "no debugger")))

(deftest live-background-job
  (with-tools (tools root) '()
    (tool tools "repl-spawn")
    (let ((r (tool tools "repl-eval" "code" "(progn (sleep 3) :done)" "timeout" 1)))
      (ok (has "Still running as job j1" r))
      (ok (has ":DONE" (tool tools "job-wait" "id" "j1" "timeout" 30))))))

(deftest live-close-kills-spawned-images
  (with-tools (tools root) '()
    (tool tools "repl-spawn")
    (let ((connections (alexandria:hash-table-values
                        (lisp-mcp::state-connections (lisp-mcp/agent::lisp-tools-state tools)))))
      (ok (= 1 (length connections)))
      (close-lisp-tools tools)
      (ok (notany #'repl:repl-connected-p connections))
      ;; #18: the image has exited when close returns, so its working
      ;; directory (the root) can be removed at once, on Windows too.
      (ok (notany (lambda (c) (process-protocol:alive-p (repl:connection-process c)))
                  connections)
          "the spawned image has exited")
      (ok (progn (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore) t)
          "the root can be deleted right away")
      (ok (typep (failure (tool tools "repl-list")) 'a:tool-unavailable)))))

(deftest live-observe-attached-image
  (with-tools (full root) '()
    (tool full "repl-spawn")
    (let* ((r (tool full "repl-eval" "code" "(slynk:create-server :port 0 :dont-close t)"))
           (port (parse-integer r :start (+ 3 (search "=> " r)) :junk-allowed t)))
      (ok (integerp port))
      (with-tools (watch root2 :mode :observe) '()
        (ok (stringp (tool watch "repl-connect" "port" port)))
        (ok (has "=> 3" (tool watch "repl-eval" "code" "(+ 1 2)")))
        (ok (has "=> " (tool watch "repl-eval" "code" "(length *features*)")))
        (ok (typep (failure (tool watch "repl-eval" "code" "(defparameter *observed* 1)"))
                   'observe-mode-refused))
        (ok (has "=> NIL" (tool full "repl-eval" "code" "(boundp '*observed*)"))
            "the refused form never reached the image")
        (close-lisp-tools watch))
      (ok (has "=> 3" (tool full "repl-eval" "code" "(+ 1 2)"))
          "closing an observer does not stop an attached image"))))

;;; A spawned image in a cl-repo project loads the project and its OCI
;;; dependencies. cl-stack-code's image on cl-stack-sample entered the
;;; debugger on repl-load-system (MISSING-COMPONENT "cl-stack-sample"): the
;;; child's registry had only swank. Under `cl-repo run` it has the checkout
;;; and the systems cl-repo installed (alexandria here), without Quicklisp.

(defparameter +probe-asd+
  "(defsystem \"lisp-mcp-probe\" :depends-on (\"alexandria\") :components ((:file \"probe\")))")

(defparameter +probe-lisp+
  (format nil "(defpackage #:lisp-mcp-probe (:use #:cl))~%(in-package #:lisp-mcp-probe)~%(defun answer () (alexandria:iota 3))~%"))

(deftest live-spawn-loads-cl-repo-project
  (if (not (nth-value 1 (repl-protocol::find-program repl:*cl-repo-program*)))
      (skip "cl-repo is not on PATH")
      (with-tools (tools root) `(("lisp-mcp-probe.asd" ,+probe-asd+) ("probe.lisp" ,+probe-lisp+))
        (ok (has "common-lisp " (tool tools "repl-spawn")))
        (let ((load (tool tools "repl-load-system" "system" "lisp-mcp-probe")))
          (ng (has "DEBUGGER" load) (format nil "repl-load-system: ~a" load)))
        (ok (has "=> (0 1 2)" (tool tools "repl-eval" "code" "(lisp-mcp-probe::answer)"))
            "the project and its dependency are loaded")
        (ok (has "=> NIL" (tool tools "repl-eval" "code" "(find-package \"QL\")"))
            "no Quicklisp in the image"))))

(deftest live-observe-keeps-owner-debuggers
  ;; #22: an observer attached to the image does not take the debugger of a
  ;; background thread from the owner's connection
  (with-tools (full root) '()
    (tool full "repl-spawn" "backend" "swank")
    (let* ((r (tool full "repl-eval" "code" "(swank:create-server :port 0 :dont-close t)"))
           (port (parse-integer r :start (+ 3 (search "=> " r)) :junk-allowed t)))
      (with-tools (watch root2 :mode :observe) '()
        (ok (stringp (tool watch "repl-connect" "port" port "backend" "swank")))
        (tool full "repl-eval" "code"
              "(progn (sb-thread:make-thread (lambda () (sleep 1) (restart-case (error \"prod boom\") (retry-later () 7))) :name \"prod-worker\") t)")
        (ok (wait-until (lambda () (has "prod boom" (tool full "debug-state"))))
            "the owner gets the background debugger")
        (ok (not (has "prod boom" (tool watch "debug-state"))) "the observer does not")
        (close-lisp-tools watch))
      (ok (has "prod boom" (tool full "debug-state")) "still the owner's after the observer closed")
      (ok (stringp (tool full "debug-invoke-restart" "restart" 0)))
      (ok (wait-until (lambda () (has "Not in the debugger" (tool full "debug-state"))))))))

(deftest-parametrize live-interactive-restart-fails-fast
    ;; repl-protocol#10: SBCL's USE-VALUE on an undefined function prompts for
    ;; a form; the prompt fails at once (a nested debugger level) instead of
    ;; waiting on the image's stdin
    ((backend) :ids ("swank" "slynk") ("swank") ("slynk"))
  (with-tools (tools root) '()
    (tool tools "repl-spawn" "backend" backend)
    (let ((debug (tool tools "repl-eval" "code" "(no-such-fn-7c1)")))
      (ok (has "DEBUGGER level 1" debug) debug)
      (let* ((at (search "[USE-VALUE]" debug))
             (line-start (and at (1+ (position #\Newline debug :end at :from-end t))))
             (index (and line-start (parse-integer debug :start line-start :junk-allowed t))))
        (ok index "USE-VALUE is offered")
        (when index
          (let ((r (tool tools "debug-invoke-restart" "restart" index "timeout" 20)))
            (ng (has "Still running as job" r) r)
            ;; Swank: END-OF-FILE (level 2); Slynk reads "" as NIL and says so (level 1)
            (ok (has "DEBUGGER level" r) r)))))
    (ok (stringp (tool tools "debug-invoke-restart" "restart" 0)))))
