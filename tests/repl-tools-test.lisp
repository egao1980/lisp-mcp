(in-package #:lisp-mcp/tests)

;;; #129: the repl-spawn command string goes through parse-command-line, not a
;;; split on spaces.
(deftest spawn-command-words
  (let ((here *default-pathname-defaults*))
    (ok (equal '("ros" "+Q" "run" "--") (lisp-mcp::spawn-command "ros  +Q run --" here))
        "runs of spaces give no empty arguments")
    (ok (equal '("prog" "a b" "c") (lisp-mcp::spawn-command "prog \"a b\" c" here))
        "a quoted word stays one argument")))

#+windows
(deftest spawn-command-program-path-with-spaces
  (let* ((root (merge-pathnames (format nil "lisp-mcp-spawn-~36R/" (random (expt 36 6) (make-random-state t)))
                                (uiop:temporary-directory)))
         (program (merge-pathnames "Program Files/tool/sh.exe" root)))
    (ensure-directories-exist program)
    (with-open-file (s program :direction :output :if-exists :supersede) (write-line "x" s))
    (unwind-protect
         (ok (equal '("Program Files/tool/sh.exe" "x" "y")
                    (lisp-mcp::spawn-command "Program Files/tool/sh.exe x y" root))
             "an unquoted program path with a space is one argument")
      (uiop:delete-directory-tree root :validate t))))

;;; #37: a job-control stop (state T) is reported, not waited on.
#-windows
(deftest stopped-process-is-detected
  (let* ((process-protocol:*process-backend* (or process-protocol:*process-backend*
                                                 (process-backend-uiop:use-uiop-process-backend)))
         (p (process-protocol:launch '("sleep" "60"))))
    (unwind-protect
         (let ((pid (princ-to-string (process-protocol:pid p))))
           (ok (not (lisp-mcp::process-stopped-p p)) "a running process is not stopped")
           (process-protocol:run (list "kill" "-STOP" pid))
           (sleep 0.3)
           (ok (lisp-mcp::process-stopped-p p) "SIGSTOP: state T")
           (ok (search "STOPPED" (lisp-mcp::stopped-image-note p)) "the note says so")
           (process-protocol:run (list "kill" "-CONT" pid))
           (sleep 0.3)
           (ok (not (lisp-mcp::process-stopped-p p)) "SIGCONT: running again"))
      (process-protocol:kill p :force t)))
  (ok (not (lisp-mcp::process-stopped-p nil)) "no process (an attached image)"))

(deftest live-image-session
  (with-project (root)
    (write-project-file root "demo.lisp" (format nil "(defun half (x) (/ x 2))~%"))
    (ok (search "No live image" (call "repl-eval" "code" "1")))
    (ok (search "common-lisp " (call "repl-spawn")))
    (unwind-protect
         (progn
           (ok (search "=> 3" (call "repl-eval" "code" "(+ 1 2)")))
           (ok (search "path:0 ok (0 notes)" (call "repl-compile" "path" "demo.lisp" "locator" "defun half")))
           ;; compile=true on an edit compiles the changed form in the image
           (ok (search "compiled path:0 ok" (edit "op" "replace" "path" "demo.lisp" "locator" "defun half"
                                                  "code" "(defun half (x) (/ x 2))" "compile" t)))
           (ok (search "undefined variable" (edit "op" "replace" "path" "demo.lisp" "locator" "defun half"
                                                  "code" "(defun half (x) (/ x two))" "compile" t)
                       :test #'char-equal))
           (edit "op" "replace" "path" "demo.lisp" "locator" "defun half"
                 ;; the division is not a tail call: a Lisp that merges tail calls
                 ;; would have no HALF frame left to show (#143)
                 "code" "(defun half (x) (list (/ x 2)))"
                 "compile" t)
           (let ((debug (call "repl-eval" "code" "(half \"x\")")))
             (ok (search "DEBUGGER level 1" debug))
             (ok (search "ABORT" debug)))
           (ok (search "HALF" (call "debug-backtrace" "end" 10) :test #'char-equal))
           (ok (search "Aborted" (call "debug-invoke-restart" "restart" 0)))
           (ok (search "Not in the debugger" (call "debug-state")))
           (let ((r (call "repl-eval" "code" "(list 1 2)")))
             (ok (search "result id" r))
             (let ((id (parse-integer r :start (+ (search "result id " r) 10) :junk-allowed t)))
               (ok (search "CONS" (call "inspect" "result" id) :test #'char-equal))))
           (ok (search "LIST" (call "repl-arglist" "symbol" "mapcar") :test #'char-equal)))
      (call "repl-disconnect"))))

;;; 0.16.0 (repl-protocol 0.8.0): repl-eval with thread runs inside a pending
;;; debugger, with that thread's dynamic bindings; the debugger stays.
(deftest eval-in-debugger-thread
  (with-project (root)
    (call "repl-spawn")
    (unwind-protect
         (progn
           (call "repl-eval" "code" "(defvar *probe* :global)")
           (let* ((debug (call "repl-eval" "code" "(let ((*probe* :bound)) (error \"boom\"))"))
                  (at (search "(thread " debug))
                  (thread (and at (parse-integer debug :start (+ at 8) :junk-allowed t))))
             (ok (search "DEBUGGER level 1" debug))
             (ok (integerp thread) "the debugger report names its thread")
             (ok (search (format nil "(thread ~D)" thread) (call "debug-state")) "debug-state too")
             (ok (search "=> :BOUND" (call "repl-eval" "code" "*probe*" "thread" thread))
                 "eval in that thread sees its binding")
             (ok (search "=> :GLOBAL" (call "repl-eval" "code" "*probe*")) "a new thread does not")
             (ok (search "DEBUGGER level 1" (call "debug-state")) "the debugger stays")
             (ok (search "Aborted" (call "debug-invoke-restart" "restart" 0)))))
      (call "repl-disconnect"))))

;;; #80: a restart taken in a compile's debugger answers with the compile result.
(deftest restart-after-compile-debugger
  (with-project (root)
    (write-project-file root "demo.lisp" (format nil "(eval-when (:compile-toplevel) (cerror \"Go on.\" \"boom\"))~%"))
    (call "repl-spawn")
    (unwind-protect
         (progn
           (ok (search "DEBUGGER level 1" (call "repl-compile" "path" "demo.lisp" "locator" "path:0")))
           (multiple-value-bind (text error) (call "debug-invoke-restart" "restart" 0)
             (ok (not error) text)
             (ok (search "compile ok" text) text)))
      (call "repl-disconnect"))))

;;; #201: a form is compiled with the readtable its file selects.

(defparameter *bracket-file*
  "(in-package #:cl-user)

(defun plain () (list 'before))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (setf *readtable* (bracket-readtable)))

(defun pair () [1 2])

(eval-when (:compile-toplevel :load-toplevel)
  (setf *readtable* (bracket-readtable))
  (print 'selected))

(defun again () [3 4])

(setf *readtable* (copy-readtable nil))

(defun after-it () (list 'after))

(setf *readtable* 'none)

(defun broken () [5 6])
")

(defparameter *bracket-readtable-code*
  "(defun bracket-readtable ()
     (let ((table (copy-readtable nil)))
       (set-syntax-from-char (code-char 93) (code-char 41) table)
       (set-macro-character (code-char 91)
                            (lambda (stream char)
                              (declare (ignore char))
                              (cons 'vector (read-delimited-list (code-char 93) stream t)))
                            nil table)
       table))")

(deftest forms-compile-in-the-readtable-of-their-file
  (with-project (root)
    (write-project-file root "brackets.lisp" *bracket-file*)
    (call "repl-spawn")
    (unwind-protect
         (flet ((value (code) (call "repl-eval" "code" code))
                (compiled (locator)
                  (let ((text (call "repl-compile" "path" "brackets.lisp" "locator" locator)))
                    (ok (search "ok (0 notes)" text) text))))
           (value *bracket-readtable-code*)
           (testing "repl-compile"
             (compiled "defun pair")
             (ok (search "=> #(1 2)" (value "(pair)"))))
           (testing "an eval-when for compile time only, whose last value is no readtable"
             (compiled "defun again")
             (ok (search "=> #(3 4)" (value "(again)"))))
           (testing "before the selection, and after a switch back"
             (compiled "defun plain")
             (compiled "defun after-it"))
           (testing "edit with compile"
             (let ((text (edit "op" "replace" "path" "brackets.lisp" "locator" "defun pair"
                               "code" "(defun pair () [7 8 9])" "compile" t)))
               (ok (search "ok (0 notes)" text) text))
             (ok (search "=> #(7 8 9)" (value "(pair)"))))
           (testing "the image keeps its own readtable"
             (ok (search "=> \"[1\"" (value "(symbol-name '[1)"))))
           (testing "a selection that gives no readtable is an error in the image"
             (ok (search "DEBUGGER level 1"
                         (call "repl-compile" "path" "brackets.lisp" "locator" "defun broken")))
             (call "debug-invoke-restart" "restart" 0)))
      (call "repl-disconnect"))))

;;; #163: the same through an incompatible defstruct redefinition (CONTINUE).
(deftest restart-after-defstruct-redefinition
  (with-project (root)
    (write-project-file root "demo.lisp" (format nil "(in-package #:cl-user)~%(defstruct repro163 a)~%"))
    (call "repl-spawn")
    (unwind-protect
         (progn
           (ok (search "ok" (call "repl-compile" "path" "demo.lisp" "locator" "defstruct repro163")))
           (write-project-file root "demo.lisp" (format nil "(in-package #:cl-user)~%(defstruct repro163 a b)~%"))
           (ok (search "DEBUGGER level 1" (call "repl-compile" "path" "demo.lisp" "locator" "defstruct repro163")))
           (multiple-value-bind (text error) (call "debug-invoke-restart" "restart" 0)
             (ok (not error) text)
             (ok (not (search "no applicable method" text :test #'char-equal)) text)))
      (call "repl-disconnect"))))

;;; #88: a whole-file compile leaves no fasl next to the source.
(deftest whole-file-compile-leaves-no-fasl-beside-the-source
  (with-project (root)
    (write-project-file root "src/demo.lisp" (format nil "(defun half (x) (/ x 2))~%"))
    (call "repl-spawn")
    (unwind-protect
         (progn
           (ok (search "ok (0 notes), loaded" (call "repl-compile" "path" "src/demo.lisp")))
           (ok (search "=> 2" (call "repl-eval" "code" "(half 4)")) "the file was loaded")
           (ok (equal '("demo.lisp") (mapcar #'file-namestring (directory (merge-pathnames "src/*.*" root))))
               "only the source is in src/"))
      (call "repl-disconnect"))))

;;; 0.8.0: what a Lisp image says about itself, `context`, and trace.
(deftest lisp-image-capabilities-context-and-trace
  (with-project (root)
    (call "repl-spawn" "backend" "swank")
    (unwind-protect
         (progn
           (let ((list (call "repl-list")))
             (ok (search "*swank-1: common-lisp " list))
             (ok (search "context COMMON-LISP-USER" list))
             (ok (search "capabilities: eval output interrupt" list))
             (ok (search " xref " list)))
           ;; context is the package
           (ok (search "=> \"COMMON-LISP\"" (call "repl-eval" "code" "(package-name *package*)" "package" "COMMON-LISP")))
           (ok (search "=> \"COMMON-LISP\"" (call "repl-eval" "code" "(package-name *package*)" "context" "COMMON-LISP")))
           ;; cl:trace: the entries are in the evaluation's output
           (call "repl-eval" "code" "(defun twice (x) (* 2 x))")
           (ok (search "Tracing: " (call "repl-trace" "function" "twice")))
           (ok (search "TWICE 4" (call "repl-eval" "code" "(twice 4)")))
           (ok (search "Trace off" (call "repl-trace" "function" "twice" "on" nil)))
           (multiple-value-bind (text error) (call "repl-trace")
             (ok error)
             (ok (search "needs the capability trace-all, which swank-1 (common-lisp) does not have" text))))
      (call "repl-disconnect"))))

(deftest inspector-handles-on-one-swank-image-from-two-connections
  ;; #111: Swank keeps one inspector for the whole image, so a second
  ;; connection (another server, or another connection of this one) moved the
  ;; view a handle saw: inspect-part on it took the other object's part
  (with-project (root)
    (call "repl-spawn" "backend" "swank")
    (unwind-protect
         (let* ((port (parse-integer (call "repl-eval" "code" "(swank:create-server :port 0 :dont-close t)")
                                     :start 3 :junk-allowed t)))
           (ok (search "second" (call "repl-connect" "backend" "swank" "port" port "name" "second")))
           (let* ((alpha (call "inspect" "connection" "swank-1" "code" "(list :alpha (vector :alpha-inner))"))
                  (handle (subseq alpha (+ (search "[inspector " alpha) 11) (search "]" alpha :start2 (search "[inspector " alpha)))))
             (call "inspect" "connection" "second" "code" "(list :bravo :bravo2 (vector :bravo-inner))")
             (let ((part (call "inspect-part" "connection" "swank-1" "inspector" handle "index" 2)))
               (ok (search "ALPHA-INNER" part :test #'char-equal) part)
               (ok (not (search "BRAVO" part :test #'char-equal)) "not the other connection's view"))))
      (call "repl-disconnect" "connection" "second" "kill" nil)
      (call "repl-disconnect" "connection" "swank-1"))))

(deftest kill-on-an-attached-image-says-it-keeps-running
  ;; #168: repl-disconnect kill=true on an image reached with repl-connect stops
  ;; nothing; the result says so and gives the pid to stop it by.
  (with-project (root)
    (call "repl-spawn" "name" "owner")
    (unwind-protect
         (let ((port (parse-integer (call "repl-eval" "connection" "owner" "code" "(slynk:create-server :port 0 :dont-close t)")
                                    :start 3 :junk-allowed t))
               (pid (string-trim '(#\Space #\Newline)
                                 (subseq (call "repl-eval" "connection" "owner" "code" "(slynk-backend:getpid)") 3))))
           (call "repl-connect" "port" port "name" "peer")
           (let ((text (call "repl-disconnect" "connection" "peer" "kill" t)))
             (ok (search "Disconnected peer" text) text)
             (ok (search "nothing was killed" text) text)
             (ok (search (format nil "pid ~A" (subseq pid 0 (position #\Newline pid))) text) text))
           (ok (search "=> 3" (call "repl-eval" "connection" "owner" "code" "(+ 1 2)")) "the image still runs"))
      (call "repl-disconnect" "connection" "owner"))))

(defun wait-for (predicate &key (seconds 10))
  (loop repeat (* seconds 20)
        when (funcall predicate) return t
        do (sleep 0.05)))

(deftest live-notifications-resources-and-hybrid-tools
  (with-project (root)
    (write-project-file root "demo.lisp"
                        (format nil "(defun half (x) (/ x 2))~%~%(defun quarter (x) (half (half x)))~%~%(defun never-loaded () 0)~%"))
    (call "repl-spawn" "backend" "swank")
    (unwind-protect
         (collecting-notifications (sent)
           (flet ((logged (text &optional level)
                    (find-if (lambda (n) (and (string= (car n) "notifications/message")
                                              (or (null level) (equal level (gethash "level" (cdr n))))
                                              (search text (gethash "data" (cdr n)))))
                             sent))
                  (send-output (text)
                    (call "repl-eval" "code"
                          (format nil "(swank::send-to-emacs (list :write-string (format nil \"~A~~%\")))" text))))
             (call "repl-eval" "code" "(progn (defun half (x) (/ x 2)) (defun quarter (x) (half (half x))))")
             ;; live outline: which definitions the image has
             (let ((outline (call "source-outline" "path" "demo.lisp" "live" t)))
               (ok (search "half (x)  [path:0] [image: defined]" outline))
               (ok (search "never-loaded ()  [path:2] [image: not loaded]" outline)))
             (let ((refs (call "source-find-references" "symbol" "half" "live" t)))
               (ok (search "[image] who-calls" refs))
               (ok (search "QUARTER" refs :test #'char-equal)))
             ;; output the image sends outside a request (what a REPL's redirected
             ;; streams send) updates the resource; no log message until the
             ;; client sets a level (#105)
             (dispatch "resources/subscribe" "uri" "repl://swank-1/output")
             (send-output "from-thread")
             (ok (wait-for (lambda () (find "notifications/resources/updated" sent :key #'car :test #'string=)))
                 "output resource update")
             (ok (wait-for (lambda () (search "from-thread" (resource-text "repl://swank-1/output"))))
                 "repl://swank-1/output has the text")
             (ok (not (logged "from-thread")) "no output log message without logging/setLevel")
             ;; entering the debugger: resource only
             (call "repl-eval" "code" "(error \"announced\")")
             (ok (search "announced" (resource-text "repl://swank-1/debugger")))
             (ok (find "notifications/resources/updated" sent :key #'car :test #'string=))
             (ok (not (logged "entered the debugger")) "no debugger log message without logging/setLevel")
             (call "debug-invoke-restart" "restart" 0)
             (ok (search "Not in the debugger" (resource-text "repl://swank-1/debugger")))
             ;; the client opts in: output and the debugger become log messages
             (dispatch "logging/setLevel" "level" "info")
             (send-output "after-set-level")
             (ok (wait-for (lambda () (logged "after-set-level" "info"))) "output log message after setLevel")
             (call "repl-eval" "code" "(error \"announced-again\")")
             (ok (wait-for (lambda () (logged "entered the debugger" "warning"))) "debugger log message after setLevel")
             (call "debug-invoke-restart" "restart" 0)
             ;; still filtered by that level
             (dispatch "logging/setLevel" "level" "error")
             (send-output "filtered-out")
             (ok (wait-for (lambda () (search "filtered-out" (resource-text "repl://swank-1/output")))))
             (ok (not (logged "filtered-out")) "info output below the error level")
             ;; stepping
             (call "repl-eval" "code" "(defun stepped (x) (declare (optimize (debug 3) (speed 0))) (let ((y (1+ x))) (* y 2)))")
             (ok (search "DEBUGGER" (call "repl-eval" "code" "(step (stepped 1))")))
             (ok (loop repeat 20
                       for text = (call "debug-step" "mode" "out")
                         thereis (search "=> 4" text)))))
      (call "repl-disconnect"))))

;;; #112: no backend is Slynk; Swank loads only when a call names it, so a
;;; default image never has :SWANK on *FEATURES* while it compiles libraries.
(deftest default-backend-is-slynk
  (with-project (root)
    (ok (search "slynk-1" (call "repl-spawn")))
    (unwind-protect
         (progn
           (ok (search "*slynk-1: common-lisp " (call "repl-list")))
           (ok (search "=> NIL" (call "repl-eval" "code" "(find-package \"SWANK\")")) "no SWANK package")
           (ok (search "=> NIL" (call "repl-eval" "code" "(find :swank *features*)")) "no :SWANK feature"))
      (call "repl-disconnect"))
    (ok (search "swank-1" (call "repl-spawn" "backend" "swank")))
    (unwind-protect
         (ok (search "=> T" (call "repl-eval" "code" "(and (find-package \"SWANK\") t)")) "swank on request")
      (call "repl-disconnect"))))

(deftest slynk-channels
  (with-project (root)
    (call "repl-spawn" "backend" "slynk")
    (unwind-protect
         (progn
           (ok (search "Channel channel-1 open" (call "repl-channel-open")))
           (let ((r (call "repl-eval" "channel" "channel-1" "code" "(list 1 2 3)")))
             (ok (search "=> (1 2 3)   #v0:0" r)))
           (ok (search "=> 3" (call "repl-eval" "channel" "channel-1" "code" "(length #v0:0)")))
           (ok (search "CONS" (call "inspect-history" "channel" "channel-1" "entry" 0) :test #'char-equal))
           (ok (search "channel-1: package" (call "repl-channel-list")))
           (ok (search "Closed channel-1" (call "repl-channel-close" "channel" "channel-1"))))
      (call "repl-disconnect"))
    ;; Swank has no channels
    (call "repl-spawn" "backend" "swank")
    (unwind-protect
         (multiple-value-bind (text error) (call "repl-channel-open")
           (ok error)
           (ok (search "needs the capability channels, which swank-1 (common-lisp) does not have" text)))
      (call "repl-disconnect"))))

(deftest build-output-is-trimmed
  "repl-load-system / repl-run-tests returned every '; compiling file' and
   '; wrote' line plus Rove's colour codes; warnings and results stay."
  (let ((esc (code-char 27)))
    (ok (equal (lisp-mcp::quiet-build-output
                (format nil "; compiling file \"/a.lisp\" (written 1 NOV):~%~%; wrote /a.fasl~%~
                             ; compilation finished in 0:00:00.001~%WARNING: w~%~%~%~
                             ~C[32m✓ ~C[0m~C[90mExpect X~C[0m~%" esc esc esc esc))
               (format nil "WARNING: w~%~%✓ Expect X~%")))))
