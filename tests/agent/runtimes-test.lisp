(in-package #:lisp-mcp/agent/tests)

;;; 0.8.0: sessions that are not Lisp images (Python, a shell) through the
;;; tool source: spawn, eval, an error stop, a tool the runtime cannot do,
;;; permission resources, image events. A runtime's test runs when its program
;;; is on PATH and its backend system is installed; otherwise it is skipped.

(defun runtime-missing (system &rest programs)
  "NIL when one of PROGRAMS is on PATH and the backend SYSTEM is installed (and
not older than its floor in *BACKENDS*), else the reason to skip."
  (let ((found (asdf:find-system system nil))
        (floor (fifth (find system lisp-mcp::*backends* :key #'second :test #'equal))))
    (cond ((notany (lambda (p) (nth-value 1 (repl:find-program p))) programs)
           (format nil "~{~A~^ / ~} is not on PATH" programs))
          ((not found)
           (format nil "the system ~A is not installed" system))
          ((and floor (not (asdf:version-satisfies found floor)))
           (format nil "the system ~A ~A is older than ~A" system (asdf:component-version found) floor)))))

(defun said (runtime what text)
  "Print what a call answered (a CI log then shows what ran). → TEXT"
  (format t "~&    [agent ~A] ~A → ~A~%" runtime what
          (substitute #\| #\Newline (subseq text 0 (min 160 (length text)))))
  text)

(defun wait-until (predicate &key (seconds 20))
  (loop repeat (* seconds 20)
        when (funcall predicate) return t
        do (sleep 0.05)))

(deftest missing-backend-system-is-a-tool-input-error
  (with-tools (tools root) '()
    (let* ((lisp-mcp::*backends* '(("python" "repl-backend-nonesuch" "MAKE-NONESUCH-BACKEND" :command)))
           (c (failure (tool tools "repl-spawn" "backend" "python"))))
      (ok (typep c 'a:tool-input-error))
      (ok (has "needs the system repl-backend-nonesuch" (message c)))
      (ok (has "Install repl-backend-nonesuch" (message c))))
    (ok (equal '("image:spawn") (resources tools "repl-spawn")))
    (ok (equal '("image:spawn") (resources tools "repl-spawn" "backend" "slynk")))
    (ok (equal '("image:spawn:python") (resources tools "repl-spawn" "backend" "python")))
    (ok (equal '("image:spawn:shell") (resources tools "repl-spawn" "backend" "shell" "program" "zsh")))
    (ok (equal '("image:node:ws://127.0.0.1:9229/abc")
               (resources tools "repl-connect" "backend" "node" "url" "ws://127.0.0.1:9229/abc"))
        "#47: an attach that is not Lisp names its backend")
    (ok (equal '("image:python:127.0.0.1:5000")
               (resources tools "repl-connect" "backend" "python" "port" 5000)))
    (ok (equal '("image:powershell:example.org:5001")
               (resources tools "repl-connect" "backend" "powershell" "host" "example.org" "port" 5001)))
    (ok (equal '("image:127.0.0.1:4005") (resources tools "repl-connect" "backend" "slynk" "port" 4005))
        "a Lisp attach keeps image:host:port")))

(deftest python-session-through-the-tool-source
  (let ((missing (runtime-missing "repl-backend-python" "python3")))
    (if missing
        (progn (format t "~&    [agent python] skipped: ~A~%" missing)
               (skip (format nil "python: ~A" missing)))
        (let ((events '()))
          (with-tools (tools root :on-image-event (lambda (source event)
                                                    (declare (ignore source))
                                                    (push event events)))
              '()
            (let ((spawned (said "python" "repl-spawn" (tool tools "repl-spawn" "backend" "python"))))
              (ok (has "python-1: python " spawned))
              (ok (has "capabilities: " spawned)))
            (ok (has "*python-1: python " (tool tools "repl-list")))
            (ok (eq :python (getf (lisp-tools-connection-info tools "python-1") :language)))
            ;; permissions: Python code is not Lisp to scan
            (ok (equal '("session:python:eval") (resources tools "repl-eval" "code" "x")))
            (ok (equal '("session:python:eval") (resources tools "inspect" "code" "x")))
            (ok (equal '("session:python:load:json") (resources tools "repl-load-system" "system" "json")))
            (ok (approval-p tools "repl-eval" "code" "x") "Python code always asks")
            (ok (not (observe-safe-resources-p (resources tools "repl-eval" "code" "x")))
                "and observe mode refuses it")
            (ok (has "=> 42" (said "python" "repl-eval 6 * 7" (tool tools "repl-eval" "code" "6 * 7"))))
            (ok (has "function dumps" (tool tools "repl-eval" "code" "dumps" "context" "json")))
            ;; an error stop inside a tool call is that call's result
            (let ((stop (said "python" "repl-eval 1 / 0" (tool tools "repl-eval" "code" "1 / 0"))))
              (ok (has "DEBUGGER level 1" stop))
              (ok (has "ZeroDivisionError" stop)))
            (ok (null (lisp-tools-pending-events tools)) "no image event for it")
            (ok (equal '("restart:abort") (resources tools "debug-invoke-restart" "restart" 0)))
            (ok (has "Aborted" (said "python" "debug-invoke-restart 0"
                                     (tool tools "debug-invoke-restart" "restart" 0))))
            (ok (wait-until (lambda () (find :debugger-return events :key #'image-event-kind)))
                "leaving the stop is a :debugger-return event")
            ;; trace entries come with the next result
            (tool tools "repl-eval" "code" (format nil "def add(a, b):~%    return a + b"))
            (ok (has "Tracing: " (tool tools "repl-trace" "function" "add")))
            (ok (has "add returned 8" (said "python" "repl-eval add(4, 4), traced"
                                            (tool tools "repl-eval" "code" "add(4, 4)"))))
            ;; a tool Python cannot do
            (let ((c (failure (tool tools "repl-xref" "type" "calls" "symbol" "add"))))
              (said "python" "repl-xref" (or (message c) "no error"))
              (ok (typep c 'a:tool-input-error))
              (ok (has "needs the capability xref, which python-1 (python) does not have" (message c)))
              (ok (has "It offers: eval" (message c))))
            ;; a call past its timeout ends as a :job event
            (ok (has "Still running as job j" (said "python" "repl-eval sleep, timeout 1"
                                                    (tool tools "repl-eval" "code" (format nil "import time~%time.sleep(3)~%7")
                                                          "timeout" 1))))
            (ok (wait-until (lambda () (find :job events :key #'image-event-kind)))
                "the detached job's end is a :job event")
            (let ((job (find :job events :key #'image-event-kind)))
              (when job
                (said "python" "job event" (image-event-text job))
                (ok (equal "python-1" (image-event-connection job)))
                (ok (has "=> 7" (image-event-text job)))))
            (ok (has "Disconnected python-1" (tool tools "repl-disconnect"))))))))

(deftest shell-session-through-the-tool-source
  (let ((missing (runtime-missing "repl-backend-shell" "bash" "sh")))
    (if missing
        (progn (format t "~&    [agent shell] skipped: ~A~%" missing)
               (skip (format nil "shell: ~A" missing)))
        (with-tools (tools root) '()
          (let ((spawned (said "shell" "repl-spawn" (tool tools "repl-spawn" "backend" "shell"))))
            (ok (has "shell-1: shell " spawned)))
          ;; a shell command reads as Lisp symbols: it must not pass as a read
          (ok (equal '("session:shell:eval") (resources tools "repl-eval" "code" "rm -rf build")))
          (ok (approval-p tools "repl-eval" "code" "ls") "shell code always asks")
          (ok (not (observe-safe-resources-p (resources tools "repl-eval" "code" "ls"))))
          (ok (equal '("session:shell:load:lib.sh") (resources tools "repl-load-system" "system" "lib.sh")))
          (let ((result (said "shell" "repl-eval echo" (tool tools "repl-eval" "code" "x=5; echo hello"))))
            (ok (has "hello" result))
            (ok (has "=> 0" result)))
          (ok (has "5" (tool tools "repl-eval" "code" "echo $x")))
          ;; a failing command is a result; a shell has no debugger
          (ok (has "=> 3" (said "shell" "repl-eval (exit 3)" (tool tools "repl-eval" "code" "(exit 3)"))))
          (ok (null (lisp-tools-pending-events tools)))
          (let ((c (failure (tool tools "debug-backtrace"))))
            (said "shell" "debug-backtrace" (or (message c) "no error"))
            (ok (typep c 'a:tool-input-error))
            (ok (has "needs the capability backtrace, which shell-1 (shell) does not have" (message c))))
          (let ((c (failure (tool tools "repl-run-tests" "system" "demo"))))
            (ok (typep c 'a:tool-input-error))
            (ok (has "needs a Common Lisp image" (message c))))
          (ok (has "Disconnected shell-1" (tool tools "repl-disconnect")))))))
