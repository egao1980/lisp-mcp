(in-package #:lisp-mcp/tests)

;;; 0.14.0 (#43): tools/list shows the tools a live connection can run, by
;;; the visibility program (logic-protocol Datalog). Fake connections give
;;; the connection mixes without spawning; their capability sets are the ones
;;; the real backends report (SBCL over Swank, Python, bash).

(defclass fake-connection (repl-protocol:repl-connection)
  ((capabilities :initarg :capabilities :reader fake-capabilities)
   (language :initarg :language :reader fake-language)
   (listener :initform nil :accessor fake-listener))
  (:default-initargs :backend nil))

(defmethod repl-protocol:repl-capabilities ((c fake-connection)) (fake-capabilities c))
(defmethod repl-protocol:repl-connection-info ((c fake-connection))
  (make-instance 'repl-protocol:connection-info :language (fake-language c) :implementation "fake"))
(defmethod repl-protocol:repl-connected-p ((c fake-connection)) t)
(defmethod repl-protocol:repl-disconnect ((c fake-connection) &key kill) (declare (ignore kill)) nil)
(defmethod repl-protocol:repl-event-listener ((c fake-connection)) (fake-listener c))
(defmethod (setf repl-protocol:repl-event-listener) (function (c fake-connection))
  (setf (fake-listener c) function))

(defparameter *fake-runtimes*
  `((:lisp :common-lisp ,(set-difference (repl-protocol:known-capabilities) '(:channels :trace-all :trace-values)))
    (:python :python (:eval :output :interrupt :eval-context :namespaces :load-unit :reload-unit
                      :compile-string :compile-file :compiler-notes :redefine-function
                      :redefine-class-in-place :break-on-error :backtrace :frame-locals
                      :frame-source :eval-in-frame :step :inspect :inspect-frame-var
                      :inspect-condition :describe :documentation :arglist :completions :apropos
                      :find-definitions :trace-function :trace-all :trace-values :threads))
    (:shell :shell (:eval :output :eval-context :load-unit :reload-unit :compile-string
                    :compile-file :compiler-notes :redefine-function :describe :trace-all
                    :inspect :completions :apropos :find-definitions :macroexpand :trace-function
                    :trace-values :threads :kill-thread :documentation :arglist :interrupt)))
  "(runtime language capabilities) of the fake connections.")

(defun add-fake (runtime &optional (name (string-downcase runtime)) capabilities)
  "Register a fake connection NAME of RUNTIME (or with CAPABILITIES) in the current state."
  (destructuring-bind (language caps) (rest (assoc runtime *fake-runtimes*))
    (lisp-mcp::add-connection name (make-instance 'fake-connection :language language
                                                                   :capabilities (or capabilities caps)))))

(defun listed ()
  "Names tools/list shows now."
  (mapcar #'mcp:mcp-tool-name (mcp:list-tools *server*)))

(defun listed-p (name) (and (member name (listed) :test #'string=) t))

(defparameter *no-connection-tools*
  '("source-outline" "source-read" "source-check" "source-find-definitions" "source-find-references"
    "source-packages" "edit" "repl-spawn" "repl-connect" "repl-list" "repl-disconnect"
    "output-read" "job-list" "job-status" "job-wait" "job-cancel")
  "What a server with no connection lists: the tools that need none.")

(deftest no-connection-lists-the-tools-that-need-none
  (with-project (root)
    (ok (equal (sort (listed) #'string<) (sort (copy-list *no-connection-tools*) #'string<)))
    (let ((text (call "repl-list")))
      (ok (search "No connections" text))
      (ok (search "Hidden until a connection can run them: repl-eval, " text)))
    (ok (search "repl-xref is hidden: it needs xref; nothing is connected" (call "repl-list" "tool" "repl-xref")))
    (ok (search "repl-spawn is listed: it needs no connection." (call "repl-list" "tool" "repl-spawn")))
    (ok (search "No tool nope" (call "repl-list" "tool" "nope")))
    ;; a client that cached a longer list can still call a hidden tool
    (multiple-value-bind (text error) (call "repl-eval" "code" "1")
      (ok error "a hidden tool answers a tool error")
      (ok (search "No live image" text)))))

(deftest connection-mixes
  ;; (runtimes listed hidden): tools that must be listed and hidden for the mix
  (loop for (mix must-list must-hide)
          in '((() ("repl-spawn" "edit") ("repl-eval" "debug-backtrace" "inspect" "repl-run-tests"))
               ((:lisp) ("repl-eval" "repl-run-tests" "repl-xref" "debug-restart-frame" "inspect-action")
                ("repl-channel-open" "inspect-history"))
               ((:python) ("repl-eval" "debug-backtrace" "debug-step" "inspect" "repl-trace")
                ("repl-run-tests" "repl-xref" "repl-macroexpand" "debug-restart-frame" "inspect-action"))
               ((:shell) ("repl-eval" "repl-macroexpand" "inspect" "repl-threads")
                ("repl-run-tests" "debug-backtrace" "debug-state" "repl-xref" "inspect-condition"))
               ((:lisp :python) ("repl-eval" "repl-run-tests" "repl-xref" "debug-step")
                ("repl-channel-open" "inspect-history")))
        do (with-project (root)
             (dolist (runtime mix) (add-fake runtime))
             (let ((names (listed)))
               (dolist (tool *no-connection-tools*)
                 (ok (member tool names :test #'string=) (format nil "~S: ~A listed" mix tool)))
               (dolist (tool must-list)
                 (ok (member tool names :test #'string=) (format nil "~S: ~A listed" mix tool)))
               (dolist (tool must-hide)
                 (ok (not (member tool names :test #'string=)) (format nil "~S: ~A hidden" mix tool)))))))

(deftest one-connection-must-have-every-need
  (with-project (root)
    ;; inspect-history needs channels and inspect: two connections with one each do not do
    (add-fake :lisp "a" '(:channels))
    (add-fake :lisp "b" '(:inspect))
    (ok (not (listed-p "inspect-history")))
    (ok (listed-p "repl-channel-list"))
    (ok (listed-p "inspect-part"))
    (add-fake :lisp "c" '(:channels :inspect))
    (ok (listed-p "inspect-history"))))

(deftest hidden-tool-explanations
  (with-project (root)
    (add-fake :python "py")
    (let ((text (call "repl-list" "tool" "repl-run-tests")))
      (ok (search "repl-run-tests is hidden: it needs eval, a Common Lisp image." text))
      (ok (search "py: not a Common Lisp image" text)))
    (ok (search "py: no xref" (call "repl-list" "tool" "repl-xref")))
    (ok (search "repl-eval is listed: connection py can run it." (call "repl-list" "tool" "repl-eval")))
    (ok (search "Hidden until a connection can run them: " (call "repl-list")))
    ;; calling it anyway: the capability error names what is missing
    (multiple-value-bind (text error) (call "repl-xref" "type" "calls" "symbol" "f")
      (ok error)
      (ok (search "needs the capability xref" text)))
    (add-fake :lisp "lisp")
    (ok (search "repl-run-tests is listed: connection lisp can run it." (call "repl-list" "tool" "repl-run-tests")))))

(deftest tool-list-modes
  (ok (eq :all (lisp-mcp::parse-tool-list "ALL")))
  (ok (eq :all-until-connected (lisp-mcp::parse-tool-list " all-until-connected ")))
  (ok (eq lisp-mcp::*tool-list* (lisp-mcp::parse-tool-list "")))
  (ok (eq :live (lisp-mcp::parse-tool-list nil)))
  (ok (signals (lisp-mcp::parse-tool-list "some") 'lisp-mcp::bad-argument))
  (with-project (root)
    (let ((*server* (lisp-mcp:make-lisp-mcp-server :root root :tool-list :all)))
      (ok (= 51 (length (listed))) "all: every tool")
      (ok (not (search "Hidden" (call "repl-list"))))
      (ok (search "listed: the tool list mode is all" (call "repl-list" "tool" "repl-xref"))))
    (let ((*server* (lisp-mcp:make-lisp-mcp-server :root root :tool-list "all-until-connected")))
      (ok (= 51 (length (listed))) "all-until-connected: every tool with no connection")
      (add-fake :python "py")
      (ok (not (listed-p "repl-run-tests")) "then as live")
      (lisp-mcp::remove-connection "py")
      (ok (= 51 (length (listed)))))))

(defmacro with-notifications ((var) &body body)
  "Run BODY with VAR counting the notifications/tools/list_changed the server sends."
  `(let* ((,var 0)
          (mcp:*mcp-notifier* (lambda (method params)
                                (declare (ignore params))
                                (when (equal method "notifications/tools/list_changed") (incf ,var)))))
     ,@body))

(deftest list-changed-on-connect-and-disconnect
  (with-project (root)
    (with-notifications (sent)
      (add-fake :python "py")
      (ok (= 1 sent) "connect: sent")
      (add-fake :python "py2")
      (ok (= 1 sent) "a second connection that adds no tool: not sent")
      (lisp-mcp::remove-connection "py2")
      (ok (= 1 sent) "its disconnect: not sent")
      (add-fake :lisp "lisp")
      (ok (= 2 sent) "a Lisp image adds tools: sent")
      (lisp-mcp::remove-connection "lisp")
      (lisp-mcp::remove-connection "py")
      (ok (= 4 sent) "each disconnect that drops tools: sent")
      (ok (equal (sort (listed) #'string<) (sort (copy-list *no-connection-tools*) #'string<))))
    ;; through the tools, on a real session
    (let ((shell (shell-program)))
      (if (or (null shell) (runtime-missing "repl-backend-shell" shell))
          (skip "no shell session")
          (with-notifications (sent)
            (ok (not (nth-value 1 (call "repl-spawn" "backend" "shell" "program" shell))))
            (ok (= 1 sent) "repl-spawn: sent")
            (ok (listed-p "repl-eval"))
            (ok (not (nth-value 1 (call "repl-disconnect"))))
            (ok (= 2 sent) "repl-disconnect: sent")
            (ok (not (listed-p "repl-eval"))))))))

(deftest visibility-is-cheap
  ;; one build and one connect / disconnect, in ms; the budgets leave room for slow CI
  (with-project (root)
    (let* ((state lisp-mcp:*state*)
           (t0 (get-internal-real-time))
           (names (lisp-mcp::visible-tool-names :state state))
           (t1 (get-internal-real-time)))
      (ok names)
      (loop repeat 20 do (add-fake :lisp "lisp") (lisp-mcp::remove-connection "lisp"))
      (let ((build (/ (- t1 t0) (/ internal-time-units-per-second 1000)))
            (change (/ (- (get-internal-real-time) t1) (/ internal-time-units-per-second 1000) 40)))
        (format t "~&    visibility: build ~,2F ms, connect or disconnect ~,3F ms~%" build change)
        (ok (< build 500) "build")
        (ok (< change 50) "connect or disconnect")))))

;;; Over stdio against the real server (MAIN in a child Lisp): the client
;;; sees list_changed and a new list after repl-spawn and repl-disconnect.
(deftest list-changed-over-stdio
  (with-project (root)
    (let ((command (server-child-command root))
          (shell (shell-program))
          (log (merge-pathnames "server-stderr.log" root)))
      (cond ((null command) (skip "this Lisp cannot start itself (current-lisp-command)"))
            ((or (null shell) (runtime-missing "repl-backend-shell" shell)) (skip "no shell session"))
            (t
             (let ((client (mcp:mcp-connect :backend (mcp-backend-stdio:make-stdio-mcp-backend)
                                            :command command :directory root :error-output log
                                            :era :legacy :name "lisp-mcp-test")))
               (unwind-protect
                    (flet ((names () (mapcar #'mcp:mcp-tool-name (mcp:list-tools client :timeout 120)))
                           (generation () (mcp:mcp-client-tools-generation client))
                           (settle (before)
                             ;; the notification can come just after the call's answer
                             (loop repeat 50 until (> (mcp:mcp-client-tools-generation client) before)
                                   do (sleep 0.1))))
                      (mcp:mcp-initialize client)
                      (let ((before (names)) (g0 (generation)))
                        (ok (not (member "repl-eval" before :test #'string=)) "no connection: no repl-eval")
                        (funcall (client-caller client) "repl-spawn" "backend" "shell" "program" shell)
                        (settle g0)
                        (ok (> (generation) g0) "list_changed after repl-spawn")
                        (ok (member "repl-eval" (names) :test #'string=) "repl-eval listed")
                        (let ((g1 (generation)))
                          (funcall (client-caller client) "repl-disconnect")
                          (settle g1)
                          (ok (> (generation) g1) "list_changed after repl-disconnect"))
                        (ok (equal before (names)) "back to the first list")))
                 (mcp-backend-stdio:close-stdio-mcp-client client :timeout 10))))))))
