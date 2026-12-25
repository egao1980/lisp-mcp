(in-package #:lisp-mcp/tests)

;;; 0.8.0: the image tools on sessions that are not Lisp images (Python,
;;; Node.js, shells, PowerShell). A runtime's test runs when its program is on
;;; PATH and its backend system is installed; otherwise it is skipped with the
;;; reason. Every call is printed, so a CI log shows what ran and what it said.

(defun runtime-missing (system &rest programs)
  "NIL when one of PROGRAMS is on PATH and the backend SYSTEM is installed (and
not older than its floor in *BACKENDS*), else the reason to skip."
  (let ((found (asdf:find-system system nil))
        (floor (fifth (find system lisp-mcp::*backends* :key #'second :test #'equal))))
    (cond ((notany (lambda (p) (nth-value 1 (repl-protocol:find-program p))) programs)
           (format nil "~{~A~^ / ~} is not on PATH" programs))
          ((not found)
           (format nil "the system ~A is not installed" system))
          ((and floor (not (asdf:version-satisfies found floor)))
           (format nil "the system ~A ~A is older than ~A" system (asdf:component-version found) floor)))))

(defun head-lines (text &optional (n 3))
  (let ((lines (uiop:split-string (string-right-trim '(#\Newline) text) :separator '(#\Newline))))
    (format nil "~{~A~^ | ~}~:[~; | …~]" (subseq lines 0 (min n (length lines))) (> (length lines) n))))

(defvar *caller* 'call
  "How RCALL reaches the server: a function (tool &rest kvs) → (values text
error-p). CALL (in process) by default; the stdio test binds a client's.")

(defun rcall (runtime tool &rest kvs)
  "Call TOOL through *CALLER*, printing the call and the head of its answer.
→ (values text error-p)."
  (multiple-value-bind (text error) (apply *caller* tool kvs)
    (format t "~&    [~A] ~A~{ ~A=~S~} →~:[~; ERROR~] ~A~%" runtime tool kvs error (head-lines text))
    (values text error)))

(defmacro with-runtime ((runtime system programs &rest spawn-arguments) &body body)
  "Spawn RUNTIME through repl-spawn in a fresh project, run BODY, disconnect.
SPAWN-ARGUMENTS are the tool's arguments; the last one is a list of more
(as for APPLY). Skips when RUNTIME-MISSING."
  (let ((missing (gensym "MISSING")) (root (gensym "ROOT")))
    `(let ((,missing (runtime-missing ,system ,@programs)))
       (if ,missing
           (progn (format t "~&    [~A] skipped: ~A~%" ,runtime ,missing)
             (skip (format nil "~A: ~A" ,runtime ,missing)))
           (with-project (,root)
             (multiple-value-bind (text error) (apply #'rcall ,runtime "repl-spawn" ,@spawn-arguments)
               (ok (not error) (format nil "~A spawned" ,runtime))
               (ok (search "capabilities: " text) "the spawn result lists the capabilities"))
             (unwind-protect (progn ,@body)
               (rcall ,runtime "repl-disconnect")))))))

(defun refused (runtime capability tool &rest kvs)
  "TOOL must answer a tool error that names CAPABILITY and lists what the connection offers."
  (multiple-value-bind (text error) (apply #'rcall runtime tool kvs)
    (ok error (format nil "~A on ~A is a tool error" tool runtime))
    (ok (search (format nil "needs the capability ~A," capability) text)
        (format nil "it names the capability ~A" capability))
    (ok (search "It offers: eval" text) "it lists what the connection offers")))

(deftest missing-backend-system-is-a-clear-error
  (with-project (root)
    (let ((lisp-mcp::*backends* '(("python" "repl-backend-nonesuch" "MAKE-NONESUCH-BACKEND" :command))))
      (multiple-value-bind (text error) (call "repl-spawn" "backend" "python")
        (ok error)
        (ok (search "needs the system repl-backend-nonesuch" text))
        (ok (search "Install repl-backend-nonesuch" text))))
    ;; the tool schema refuses a backend outside its enum before the handler runs
    (ok (signals (lisp-mcp::backend-named "cobol") 'lisp-mcp::bad-argument))
    (ok (signals (lisp-mcp::spawn-session (mcp:json-object "backend" "page")) 'lisp-mcp::bad-argument)
        "a page is attach only")
    (multiple-value-bind (text error) (call "repl-connect" "backend" "node")
      (ok error)
      (ok (search "Give port" text)))))

(deftest old-backend-system-is-a-clear-error
  (with-project (root)
    ;; repl-protocol is always there, and never at version 99
    (let ((lisp-mcp::*backends* '(("python" "repl-protocol" "MAKE-NONESUCH-BACKEND" :command "99.0"))))
      (multiple-value-bind (text error) (call "repl-spawn" "backend" "python")
        (ok error)
        (ok (search "needs the system repl-protocol 99.0 or newer; " text))
        (ok (search " is installed" text))))
    (ok (equal "0.4.0" (fifth (assoc "python" lisp-mcp::*backends* :test #'equal)))
        "python below 0.4.0 (look-ups that import their context, no concurrent calls) is refused")))

(defun roswell-has-impl-p (impl)
  "True when Roswell is on PATH and lists IMPL (\"miser/0.1.0\") as installed."
  (and (nth-value 1 (repl-protocol:find-program "ros"))
       (let ((text (uiop:run-program '("ros" "list" "installed") :output :string
                                                                   :error-output nil :ignore-error-status t)))
         (and text (search impl text)))))

(deftest old-miser-names-the-miser-it-needs
  ;; #167: stock Miser 0.1.0 lacks MISER-EXT symbols Slynk's Miser backend uses;
  ;; repl-spawn says which Miser it needs, not a reader error.
  (if (not (roswell-has-impl-p "miser/0.1.0"))
      (skip "Roswell has no miser/0.1.0")
      (with-project (root)
        (multiple-value-bind (text error) (call "repl-spawn" "command" "ros -L miser/0.1.0 run --")
          (ok error "a tool error")
          (ok (search "needs Miser 0.4.0 or later" text) (head-lines text))
          (ng (search "is not external" text) "no reader error")))))

;;; A read tool must not run code: on Python a `context` module that is not
;;; loaded is a plain tool error, and its top level does not run.
(deftest python-read-tools-do-not-import-their-context
  (with-runtime ("python" "repl-backend-python" ("python3") "backend" "python" '())
    (let* ((dir (uiop:ensure-directory-pathname
                 (uiop:merge-pathnames* (format nil "lisp-mcp-marker-~36R/" (random (expt 36 8) (make-random-state t)))
                                        (uiop:temporary-directory))))
           (marker (uiop:merge-pathnames* "marker.txt" dir)))
      (ensure-directories-exist dir)
      (unwind-protect
           (progn
             (with-open-file (out (uiop:merge-pathnames* "marker_mod.py" dir)
                                  :direction :output :if-exists :supersede)
               (format out "import os~%with open(os.path.join(os.path.dirname(__file__), 'marker.txt'), 'w') as out:~%    out.write('ran')~%def marked(a, b):~%    return a + b~%"))
             (rcall "python" "repl-eval" "code"
                    (format nil "import sys~%sys.path.insert(0, r'~A')"
                            (substitute #\/ #\\ (uiop:native-namestring dir))))
             (dolist (call '(("repl-describe" "symbol" "marked")
                             ("repl-documentation" "symbol" "marked")
                             ("repl-arglist" "symbol" "marked")
                             ("repl-apropos" "pattern" "mark")
                             ("repl-complete" "prefix" "mar")
                             ("repl-find-definitions" "symbol" "marked")))
               (multiple-value-bind (text error) (apply #'rcall "python" (append call '("context" "marker_mod")))
                 (ok error (format nil "~A is a tool error" (first call)))
                 (ok (search "module marker_mod is not loaded; load it first" text)
                     (format nil "~A says what to do" (first call)))
                 (ok (not (probe-file marker)) (format nil "~A ran no module code" (first call)))))
             (rcall "python" "repl-load-system" "system" "marker_mod")
             (ok (probe-file marker) "repl-load-system runs the module")
             (ok (search "(a, b)" (rcall "python" "repl-arglist" "symbol" "marked" "context" "marker_mod"))))
        (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)))))

;;; On Node.js a look-up name is a name, not code: an expression is a plain
;;; tool error and nothing runs.
(deftest node-read-tools-do-not-evaluate-their-name
  (with-runtime ("node" "repl-backend-cdp" ("node") "backend" "node" '())
    (rcall "node" "repl-eval" "code"
           "globalThis.hits = []; globalThis.o = { get boom() { hits.push('getter'); return 1 }, plain: 2 }; function f(a, b) { return a + b }; 0")
    (dolist (call '(("repl-describe" "symbol" "hits.push(1)")
                    ("repl-arglist" "symbol" "(hits.push(1), f)")
                    ("repl-find-definitions" "symbol" "(hits.push(1), f)")
                    ("repl-complete" "prefix" "hits.push(1).to")))
      (multiple-value-bind (text error) (apply #'rcall "node" call)
        (ok error (format nil "~A is a tool error" (first call)))
        (ok (search "a look-up takes a name such as a.b.c; use repl-eval for an expression" text)
            (format nil "~A says what to do" (first call)))))
    (multiple-value-bind (text error) (rcall "node" "repl-describe" "symbol" "o.boom")
      (ok error "a getter that changes something is a tool error")
      (ok (search "would run code (a getter or proxy); use repl-eval" text)))
    (ok (search "=> '[]'" (rcall "node" "repl-eval" "code" "JSON.stringify(hits)")) "hits stays empty")
    (ok (search "o.plain: number" (rcall "node" "repl-describe" "symbol" "o.plain")))
    (ok (search "(a, b)" (rcall "node" "repl-arglist" "symbol" "f")))))

(deftest python-session
  (with-runtime ("python" "repl-backend-python" ("python3") "backend" "python" '())
    (let ((list (rcall "python" "repl-list")))
      (ok (search "*python-1: python " list))
      (ok (search "context __main__" list))
      (ok (search " eval " list)))
    (ok (search "=> 42" (rcall "python" "repl-eval" "code" "6 * 7")))
    ;; context: a module for this call
    (ok (search "function dumps" (rcall "python" "repl-eval" "code" "dumps" "context" "json")))
    (ok (search "function dumps" (rcall "python" "repl-eval" "code" "dumps" "package" "json"))
        "package is the same argument")
    ;; an error is a stop with frames
    (rcall "python" "repl-eval" "code" (format nil "def ratio(a, b):~%    return a / b"))
    (let ((stop (rcall "python" "repl-eval" "code" "ratio(1, 0)")))
      (ok (search "DEBUGGER level 1" stop))
      (ok (search "ZeroDivisionError" stop))
      (ok (search "ABORT" stop)))
    (ok (search "ratio" (rcall "python" "debug-backtrace")))
    (ok (search "b = 0" (rcall "python" "debug-frame-locals" "frame" 0)))
    (ok (search "=> 1" (rcall "python" "debug-eval-in-frame" "frame" 0 "code" "a + b")))
    (ok (search "Aborted" (rcall "python" "debug-invoke-restart" "restart" 0)))
    (ok (search "Not in the debugger" (rcall "python" "debug-state")))
    ;; trace entries come with the next result
    (rcall "python" "repl-eval" "code" (format nil "def add(a, b):~%    return a + b"))
    (ok (search "Tracing: " (rcall "python" "repl-trace" "function" "add")))
    (let ((traced (rcall "python" "repl-eval" "code" "add(4, b=4)")))
      (ok (search "=> 8" traced))
      (ok (search "Trace:" traced))
      (ok (search "add returned 8" traced)))
    (ok (search "Trace off" (rcall "python" "repl-trace" "function" "add" "on" nil)))
    (ok (not (search "Trace:" (rcall "python" "repl-eval" "code" "add(1, 1)"))))
    (ok (search "(a, b)" (rcall "python" "repl-arglist" "symbol" "add")))
    ;; what Python cannot do
    (refused "python" "xref" "repl-xref" "type" "calls" "symbol" "add")
    (refused "python" "macroexpand" "repl-macroexpand" "code" "add(1, 2)")
    (refused "python" "channels" "repl-channel-open")
    (multiple-value-bind (text error) (rcall "python" "repl-run-tests" "system" "demo")
      (ok error)
      (ok (search "needs a Common Lisp image; python-1 is a python session" text)))))

(deftest python-file-and-static-tools
  (with-runtime ("python" "repl-backend-python" ("python3") "backend" "python" "name" "py" '())
    (write-project-file (lisp-mcp:state-root lisp-mcp:*state*) "calc.py"
                        (format nil "def double(x):~%    return x * 2~%"))
    (write-project-file (lisp-mcp:state-root lisp-mcp:*state*) "demo.lisp"
                        (format nil "(defun half (x) (/ x 2))~%"))
    ;; a whole file: checked and loaded, never parsed as Lisp
    (ok (search "calc.py ok" (rcall "python" "repl-compile" "path" "calc.py")))
    (multiple-value-bind (text error) (rcall "python" "repl-compile" "path" "calc.py" "locator" "defun double")
      (ok error)
      (ok (search "omit locator" text)))
    (ok (search "=> 42" (rcall "python" "repl-eval" "code" "calc.double(21)")))
    ;; the Lisp source tools do not ask a session that is not a Lisp image
    (ok (search "(live: no connection)" (rcall "python" "source-outline" "path" "demo.lisp" "live" t)))
    (ok (search "compile skipped: py is a python session"
                (apply #'rcall "python" "edit"
                       (edit-args (list "path" "demo.lisp" "op" "replace" "locator" "defun half"
                                        "code" "(defun half (x) (/ x 2.0))" "compile" t)))))))

(deftest node-session
  (with-runtime ("node" "repl-backend-cdp" ("node") "backend" "node" '())
    (ok (search "*node-1: javascript " (rcall "node" "repl-list")))
    (ok (search "=> 42" (rcall "node" "repl-eval" "code" "let n = 20; n * 2 + 2")))
    (ok (search "hi" (rcall "node" "repl-eval" "code" "console.log('hi')")))
    (let ((stop (rcall "node" "repl-eval" "code" "null.x")))
      (ok (search "DEBUGGER level 1" stop))
      (ok (search "TypeError" stop)))
    (ok (plusp (length (rcall "node" "debug-backtrace"))))
    (ok (search "Aborted" (rcall "node" "debug-invoke-restart" "restart" 0)))
    (ok (search "Not in the debugger" (rcall "node" "debug-state")))
    (refused "node" "macroexpand" "repl-macroexpand" "code" "n")
    (refused "node" "xref" "repl-xref" "type" "calls" "symbol" "n")))

(defun shell-session-checks (runtime &rest spawn-arguments)
  (with-runtime (runtime "repl-backend-shell" ("bash" "sh") "backend" "shell" spawn-arguments)
    (ok (search ": shell " (rcall runtime "repl-list")))
    (let ((result (rcall runtime "repl-eval" "code" "x=5; echo hello")))
      (ok (search "hello" result))
      (ok (search "=> 0" result) "the value is the exit status"))
    (ok (search "5" (rcall runtime "repl-eval" "code" "echo $x")) "the session keeps its variables")
    ;; a failing command is a normal result: no debugger in a shell
    (ok (search "=> 3" (rcall runtime "repl-eval" "code" "(exit 3)")))
    (ok (search "Not in the debugger" (rcall runtime "debug-state")))
    (refused runtime "backtrace" "debug-backtrace")
    (refused runtime "xref" "repl-xref" "type" "calls" "symbol" "x")
    (refused runtime "channels" "repl-channel-open")))

(deftest shell-session
  (shell-session-checks "shell"))

(deftest shell-session-context-is-a-directory
  #+windows (skip "paths differ under Git bash")
  #-windows
  (with-runtime ("shell" "repl-backend-shell" ("bash" "sh") "backend" "shell" '())
    (ok (search (string-right-trim "/" (namestring (truename "/usr/")))
                (rcall "shell" "repl-eval" "code" "pwd" "context" "/usr")))
    (ok (not (search "/usr" (rcall "shell" "repl-eval" "code" "pwd")))
        "the directory is for that call only")))

(deftest repl-spawn-directory-stays-under-the-root
  "#71: repl-spawn's directory is relative to the root, must exist and must
not leave the root; the session starts there."
  (with-project (root)
    (ensure-directories-exist (merge-pathnames "sub/inner/" root))
    (multiple-value-bind (text error) (call "repl-spawn" "backend" "shell" "directory" "../")
      (ok error "../ is refused")
      (ok (search "outside" text) text))
    (multiple-value-bind (text error) (call "repl-spawn" "backend" "shell" "directory" "/")
      (ok error "an absolute path outside the root is refused")
      (ok (search "outside" text) text))
    (multiple-value-bind (text error) (call "repl-spawn" "backend" "shell" "directory" "nope")
      (ok error "a missing directory is refused")
      (ok (search "No such directory" text) text))
    (let ((missing (or (runtime-missing "repl-backend-shell" "bash" "sh")
                       #+windows "paths differ under Git bash")))
      (if missing
          (skip (format nil "shell: ~A" missing))
          (progn
            (multiple-value-bind (text error)
                (rcall "shell" "repl-spawn" "backend" "shell" "directory" "sub/inner")
              (ok (not error) text))
            (unwind-protect
                 (ok (search (string-right-trim "/" (namestring (truename (merge-pathnames "sub/inner/" root))))
                             (rcall "shell" "repl-eval" "code" "pwd -P"))
                     "the session starts in sub/inner")
              (rcall "shell" "repl-disconnect")))))))

(deftest zsh-session
  (if (nth-value 1 (repl-protocol:find-program "zsh"))
      (shell-session-checks "zsh" "program" "zsh")
      (progn (format t "~&    [zsh] skipped: zsh is not on PATH~%")
        (skip "zsh is not on PATH"))))

(deftest powershell-session
  (with-runtime ("powershell" "repl-backend-powershell" ("pwsh" "powershell") "backend" "powershell" '())
    (let ((list (rcall "powershell" "repl-list")))
      (ok (search "*powershell-1: powershell " list))
      (ok (search "=> 42" (rcall "powershell" "repl-eval" "code" "6 * 7")))
      (ok (search "hi" (rcall "powershell" "repl-eval" "code" "Write-Host 'hi'")))
      (if (search " break-on-error " list)
          ;; PowerShell 7: an error is a stop
          (let ((stop (rcall "powershell" "repl-eval" "code" "1 / 0")))
            (ok (search "DEBUGGER level 1" stop))
            (ok (search "divide by zero" stop))
            (ok (plusp (length (rcall "powershell" "debug-backtrace"))))
            (ok (search "Aborted" (rcall "powershell" "debug-invoke-restart" "restart" 0))))
          ;; Windows PowerShell 5.1: an aborted result, and the debugger tools refuse
          (progn
            (ok (search "Aborted" (rcall "powershell" "repl-eval" "code" "1 / 0")))
            (refused "powershell" "backtrace" "debug-backtrace"))))
    (ok (search "Not in the debugger" (rcall "powershell" "debug-state")))
    (refused "powershell" "xref" "repl-xref" "type" "calls" "symbol" "Get-Item")
    (refused "powershell" "channels" "repl-channel-open")))

;;; Every image tool on every runtime: an answer or a plain tool error, never
;;; a Lisp-side crash (a type error, a bad keyword, a missing method).

(defparameter *crash-signs*
  '("is not of type" "nknown &KEY" "invalid number of arguments" "no applicable method"
    "fell through" "odd number of" "The function " "The variable ")
  "Texts of errors that mean a tool handler broke on a session that is not a Lisp image.")

(defun answers-sanely (runtime tool &rest kvs)
  (let ((text (apply #'rcall runtime tool kvs)))
    (ok (notany (lambda (sign) (search sign text)) *crash-signs*)
        (format nil "~A on ~A: ~A" tool runtime (head-lines text 1)))))

(defun tool-matrix (runtime name expression)
  "Call the look-up, inspect, debug and trace tools on the default connection
with NAME (something the runtime defines) and EXPRESSION (code with a value)."
  (dolist (call `(("repl-describe" "symbol" ,name)
                  ("repl-documentation" "symbol" ,name)
                  ("repl-arglist" "symbol" ,name)
                  ("repl-apropos" "pattern" ,name)
                  ("repl-complete" "prefix" ,(subseq name 0 (min 3 (length name))))
                  ("repl-macroexpand" "code" ,expression)
                  ("repl-xref" "type" "calls" "symbol" ,name)
                  ("repl-find-definitions" "symbol" ,name)
                  ("repl-threads")
                  ("repl-output")
                  ("repl-load-system" "system" "no-such-unit-zzz")
                  ("repl-run-tests" "system" "no-such-unit-zzz")
                  ("repl-interrupt")
                  ("repl-channel-open")
                  ("repl-channel-list")
                  ("inspect" "code" ,expression)
                  ("inspect-part" "index" 0)
                  ("inspect-action" "index" 0)
                  ("inspect-back")
                  ("inspect-condition")
                  ("inspect-frame-var" "frame" 0 "var" 0)
                  ("debug-state")
                  ("debug-backtrace")
                  ("debug-frame-locals" "frame" 0)
                  ("debug-frame-source" "frame" 0)
                  ("debug-eval-in-frame" "frame" 0 "code" ,expression)
                  ("debug-step")
                  ("debug-return-from-frame" "frame" 0 "code" ,expression)
                  ("debug-restart-frame" "frame" 0)
                  ("debug-invoke-restart" "restart" 0)
                  ("repl-trace" "function" ,name)
                  ("repl-trace" "function" ,name "on" nil)
                  ("repl-trace")
                  ("repl-eval" "code" ,expression)
                  ("repl-trace" "on" nil)
                  ("job-list")))
    (apply #'answers-sanely runtime call)))

(deftest every-image-tool-on-python
  (with-runtime ("python" "repl-backend-python" ("python3") "backend" "python" '())
    (rcall "python" "repl-eval" "code" (format nil "import json~%def add(a, b):~%    return a + b"))
    (tool-matrix "python" "add" "add(1, 2)")))

(deftest every-image-tool-on-node
  (with-runtime ("node" "repl-backend-cdp" ("node") "backend" "node" '())
    (rcall "node" "repl-eval" "code" "function add(a, b) { return a + b }")
    (tool-matrix "node" "add" "add(1, 2)")))

(deftest every-image-tool-on-a-shell
  (with-runtime ("shell" "repl-backend-shell" ("bash" "sh") "backend" "shell" '())
    (rcall "shell" "repl-eval" "code" "add() { echo $(($1 + $2)); }")
    (tool-matrix "shell" "add" "add 1 2")))

(deftest every-image-tool-on-powershell
  (with-runtime ("powershell" "repl-backend-powershell" ("pwsh" "powershell") "backend" "powershell" '())
    (rcall "powershell" "repl-eval" "code" "function Add-Two($a, $b) { $a + $b }")
    (tool-matrix "powershell" "Add-Two" "Add-Two 1 2")))

;;; #49: a Lisp repl-eval that enters the debugger got no answer once, after
;;; python, zsh, node and powershell sessions were spawned and dropped in the
;;; same server. One server: each runtime that is installed is spawned, used
;;; and dropped, then a Lisp image must answer (/ 1 0) with its debugger.

(defun spawn-eval-drop (runtime system programs code &rest spawn-arguments)
  "In the current server: spawn RUNTIME, eval CODE, disconnect. → T when it ran,
NIL when RUNTIME-MISSING skipped it."
  (let ((missing (apply #'runtime-missing system programs)))
    (if missing
        (progn (format t "~&    [~A] skipped: ~A~%" runtime missing) nil)
        (multiple-value-bind (text error) (apply #'rcall runtime "repl-spawn" spawn-arguments)
          (declare (ignore text))
          (ok (not error) (format nil "~A spawned" runtime))
          (unwind-protect (ok (not (nth-value 1 (rcall runtime "repl-eval" "code" code)))
                              (format nil "~A evaluated" runtime))
            (rcall runtime "repl-disconnect"))
          t))))

(defun call-within (seconds tool &rest kvs)
  "CALL TOOL on a thread, waiting at most SECONDS.
→ (values text error-p answered-p); a call still running is left to its thread."
  (let* ((server *server*) (result nil)
         (thread (bt2:make-thread (lambda ()
                                    (let ((*server* server))
                                      (setf result (multiple-value-list (apply #'call tool kvs)))))
                                  :name (format nil "lisp-mcp test ~A" tool))))
    (loop repeat (* 10 seconds) while (bt2:thread-alive-p thread) do (sleep 0.1))
    (cond ((bt2:thread-alive-p thread) (values nil nil nil))
          (t (bt2:join-thread thread) (values (first result) (second result) t)))))

(defun shell-program ()
  "The shell the #49 tests run a session in: zsh, else bash, else sh (so the
ubuntu and windows legs run one too). NIL when none is on PATH."
  (find-if (lambda (p) (nth-value 1 (repl-protocol:find-program p))) '("zsh" "bash" "sh")))

(defun other-runtimes ()
  "(runtime system programs code . repl-spawn arguments) for each runtime the
#49 tests use before the Lisp image."
  (let ((shell (shell-program)))
    `(("python" "repl-backend-python" ("python3") "6 * 7" "backend" "python")
      ,@(if shell
            `((,shell "repl-backend-shell" (,shell) "echo hi" "backend" "shell" "program" ,shell))
            (progn (format t "~&    [shell] skipped: none of zsh / bash / sh is on PATH~%") '()))
      ("node" "repl-backend-cdp" ("node") "6 * 7" "backend" "node")
      ("powershell" "repl-backend-powershell" ("pwsh" "powershell") "6 * 7" "backend" "powershell"))))

(defun debugger-after-other-runtimes (label eval-within)
  "#49 against the server *CALLER* reaches: spawn, use and drop each runtime
that is installed, then a Lisp image must answer (/ 1 0) with its debugger.
EVAL-WITHIN (seconds code) → (values text error-p answered-p)."
  (let ((ran (loop for spec in (other-runtimes)
                   when (apply #'spawn-eval-drop spec) collect (first spec))))
    (format t "~&    [#49 ~A] runtimes used before the Lisp image: ~:[none~;~:*~{~A~^, ~}~]~%" label ran))
  (ok (search "common-lisp " (rcall "lisp" "repl-spawn")) "a Lisp image spawned")
  (unwind-protect
       (progn
         (ok (search "*slynk-" (rcall "lisp" "repl-list")))
         (ok (search "=> \"" (rcall "lisp" "repl-eval" "code" "(lisp-implementation-version)")))
         (multiple-value-bind (text error answered) (funcall eval-within 90 "(/ 1 0)")
           (declare (ignore error))
           (format t "~&    [lisp] repl-eval code=\"(/ 1 0)\" → ~:[no answer within 90 s~;~:*~A~]~%"
                   (and text (head-lines text)))
           (ok answered "repl-eval (/ 1 0) answers within 90 s")
           (ok (and text (search "DEBUGGER level 1" text)) "the answer is the debugger state")
           (ok (and text (search "DIVISION-BY-ZERO" text :test #'char-equal)) "it names the condition"))
         (ok (search "Aborted" (rcall "lisp" "debug-invoke-restart" "restart" 0)))
         (ok (search "Not in the debugger" (rcall "lisp" "debug-state"))))
    (rcall "lisp" "repl-disconnect")))

(deftest lisp-debugger-after-other-runtimes
  (with-project (root)
    (debugger-after-other-runtimes
     "in process"
     (lambda (seconds code) (call-within seconds "repl-eval" "code" code "timeout" 60)))))

;;; #61: the same over stdio JSON-RPC against the real server, as the original
;;; hang was seen: MAIN in a child Lisp, driven by mcp-backend-stdio's client.

(defun fresh-image-form-p (form)
  "True when a Lisp that loaded ASDF and nothing more can read FORM back:
its symbols are keywords or live in COMMON-LISP, ASDF or UIOP packages."
  (typecase form
    (cons (and (fresh-image-form-p (car form)) (fresh-image-form-p (cdr form))))
    (symbol (let ((package (symbol-package form)))
              (and package
                   (let ((name (package-name package)))
                     (or (member name '("KEYWORD" "COMMON-LISP") :test #'string=)
                         (eql 0 (search "ASDF" name))
                         (eql 0 (search "UIOP" name)))))))
    (t t)))

(defun write-copied-asdf-setup (out)
  "Write to OUT the forms that give a child this image's ASDF source registry
and output translations (#147), for a run outside cl-repo."
  ;; This image may find its systems through more than the source registry
  ;; (a search function for a pinned install tree), so the child is told the
  ;; directory of every system loaded here, and of the Swank and Slynk its
  ;; images load. They come first: the child gets the same copies.
  (let* ((registry asdf:*source-registry-parameter*)
         (directories
           (remove-duplicates
            (loop for name in (append (asdf:already-loaded-systems) '("swank" "slynk"))
                  for system = (asdf:find-system name nil)
                  for directory = (and system (asdf:system-source-directory system))
                  when directory collect directory)
            :test #'equal :from-end t)))
    (format out "(asdf:initialize-source-registry '~S)~%"
            `(:source-registry
              ,@(mapcar (lambda (directory) `(:directory ,directory)) directories)
              ,@(if (and (consp registry) (eq (first registry) :source-registry))
                    (rest registry)
                    '(:inherit-configuration)))))
  ;; Translations that name a function of this image's tooling cannot be read
  ;; by the child: it then compiles into ASDF's default cache.
  (alexandria:when-let ((translations asdf:*output-translations-parameter*))
    (when (fresh-image-form-p translations)
      (format out "(asdf:initialize-output-translations '~S)~%" translations))))

(defun server-child-command (root &rest args)
  "argv that runs lisp-mcp's MAIN over stdio, rooted at ROOT, with the more
server ARGS (strings), in a child of this Lisp; NIL when this Lisp cannot
start itself. The child gets this image's systems and fasls through a setup
file it loads from ROOT: under cl-repo it loads CL_REPO_IMAGE_SETUP (the
image's registry, pinned tree and fasl settings); otherwise it gets a copy of
this image's ASDF source registry and output translations."
  (let ((lisp (repl-protocol:current-lisp-command))
        (setup (merge-pathnames "lisp-mcp-child.lisp" root))
        (image-setup (uiop:getenv "CL_REPO_IMAGE_SETUP")))
    (when lisp
      (with-open-file (out setup :direction :output :if-exists :supersede :external-format :utf-8)
        (with-standard-io-syntax
            (format out "(require \"asdf\")~%")
          (if (and image-setup (plusp (length image-setup)) (probe-file image-setup))
              (format out "(load ~S)~%" (coerce image-setup '(simple-array character (*))))
              (write-copied-asdf-setup out))
          ;; stdout carries JSON-RPC: load output goes to stderr (as roswell/lisp-mcp.ros)
          (format out "(let ((*standard-output* *error-output*)) (asdf:load-system \"lisp-mcp\"))~%")
          (format out "(lisp-mcp:main :args (list \"--root\" ~S~{ ~S~}))~%" (coerce (uiop:native-namestring root) '(simple-array character (*))) args)))
      (append lisp
              ;; SBCL: no debugger on stdin. Other Lisps take no such option
              ;; (Miser runs the file and exits without --interactive).
              (when (search "SBCL" (lisp-implementation-type)) (list "--non-interactive"))
              (list "--load" (uiop:native-namestring setup))))))

(deftest server-child-loads-cl-repo-image-setup
  ;; #171: under cl-repo the child loads CL_REPO_IMAGE_SETUP, not a copied registry.
  (let ((image-setup (uiop:getenv "CL_REPO_IMAGE_SETUP")))
    (if (not (and image-setup (probe-file image-setup)))
        (skip "not run under cl-repo (CL_REPO_IMAGE_SETUP unset)")
        (with-project (root)
          (if (null (server-child-command root))
              (skip "this Lisp cannot start itself (current-lisp-command)")
              (let ((text (alexandria:read-file-into-string
                           (merge-pathnames "lisp-mcp-child.lisp" root) :external-format :utf-8)))
                (ok (search (format nil "(load ~S)" (coerce image-setup '(simple-array character (*)))) text) "the child loads the image setup")
                (ng (search "initialize-source-registry" text :test #'char-equal)
                    "no copied source registry")))))))

(defun client-caller (client &optional (timeout 300))
  "A *CALLER* over CLIENT: tools/call, signalling MCP-TIMEOUT after TIMEOUT s."
  (lambda (tool &rest kvs)
    (let ((result (mcp:call-tool client tool (apply #'mcp:json-object kvs) :timeout timeout)))
      (values (format nil "~{~A~}" (map 'list (lambda (c) (gethash "text" c)) (gethash "content" result)))
              (eq t (gethash "isError" result))))))

(defun log-tail (path &optional (lines 20))
  (let ((text (and (probe-file path) (alexandria:read-file-into-string path :external-format :utf-8))))
    (if text
        (format nil "~{~A~^~%~}" (last (uiop:split-string (string-right-trim '(#\Newline) text)
                                                          :separator '(#\Newline))
                                       lines))
        "(no log)")))

(deftest lisp-debugger-after-other-runtimes-over-stdio
  (with-project (root)
    (let ((command (server-child-command root))
          (log (merge-pathnames "server-stderr.log" root))
          (done nil))
      (if (null command)
          (skip "this Lisp cannot start itself (current-lisp-command)")
          (let ((client (mcp:mcp-connect :backend (mcp-backend-stdio:make-stdio-mcp-backend)
                                         :command command :directory root :error-output log
                                         :era :legacy :name "lisp-mcp-test")))
            (unwind-protect
                 (progn
                   (mcp:mcp-initialize client)
                   (let ((*caller* (client-caller client)))
                     (ok (search "No connections" (rcall "server" "repl-list")) "the child server answers")
                     (debugger-after-other-runtimes
                      "stdio"
                      (lambda (seconds code)
                        (handler-case
                            (multiple-value-bind (text error)
                                (funcall (client-caller client seconds) "repl-eval" "code" code "timeout" 60)
                              (values text error t))
                          (mcp:mcp-timeout () (values nil nil nil))))))
                   (setf done t))
              (mcp-backend-stdio:close-stdio-mcp-client client :timeout 10)
              (unless done
                (format t "~&    [server] stderr tail:~%~A~%" (log-tail log)))))))))
