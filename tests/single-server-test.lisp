(in-package #:lisp-mcp/tests)

;;; #118: one long-lived HTTP server for every session. A live server on
;;; loopback (LISP-MCP:SERVE-HTTP), driven with mcp-protocol's streamable HTTP
;;; client over http-backend-async × libuv. Images are shell sessions: cheap,
;;; and what is tested is the server's bookkeeping, not the runtime.

(defvar *test-token* "test-token-0123456789abcdefghijklmnopqrstuvwxyz")

(defmacro with-async-http (() &body body)
  "BODY with http-protocol's client bound to http-backend-async on a libuv loop
of its own (a thread that calls out needs its own)."
  (let ((eb (gensym "EB")))
    `(let* ((,eb (event-backend-libuv:make-libuv-backend))
            (http-backend-async:*event-backend-maker* (lambda () ,eb))
            (event-protocol:*event-backend* ,eb))
       (event-protocol:with-event-loop-var ((event-protocol:make-event-loop ,eb))
         (let ((http-protocol:*http-backend* (http-backend-async:make-async-backend)))
           ,@body)))))

(defmacro with-http-server ((port root &rest serve-args) &body body)
  "BODY with a lisp-mcp server rooted at ROOT serving HTTP on PORT (a fresh
one), stopped after."
  (let ((handle (gensym "HANDLE")))
    `(let* ((,port (free-port))
            (,handle (lisp-mcp:serve-http *server* :port ,port :token *test-token* ,@serve-args)))
       (declare (ignorable ,root))
       (unwind-protect (with-async-http () ,@body)
         (http-server-protocol:stop ,handle)))))

(defun http-client (port &key (token *test-token*) root notification-hook (path "/mcp"))
  "An initialized MCP client of the server on PORT at PATH: one MCP session."
  (let ((client (mcp:mcp-connect :url (format nil "http://127.0.0.1:~D~A" port path)
                                 :era :legacy :name "lisp-mcp-test"
                                 :notification-hook notification-hook
                                 :headers (append (and token `(("Authorization" . ,(format nil "Bearer ~A" token))))
                                                  (and root `(("Lisp-Mcp-Root" . ,(uiop:native-namestring root))))))))
    (mcp:mcp-initialize client)
    client))

(defun shell-or-skip ()
  "True when a shell session can be spawned; else skips."
  (if (runtime-missing "repl-backend-shell" "bash")
      (progn (skip "repl-backend-shell or bash is not installed") nil)
      t))

(defun load-closure (name)
  "Names of every system NAME depends on on this Lisp, NAME included
(asdf:system-depends-on; a :feature dependency when its feature holds)."
  (let ((seen (make-hash-table :test #'equal)))
    (labels ((dep-name (dep)
               (cond ((stringp dep) dep)
                     ((symbolp dep) (string-downcase dep))
                     ((and (consp dep) (eq (first dep) :version)) (dep-name (second dep)))
                     ;; a (:feature X dep) loads only where X holds: the closure of this Lisp's
                     ;; build (ABCL's own branch: cl-stack-icu4j#13)
                     ((and (consp dep) (eq (first dep) :feature))
                      (and (uiop:featurep (second dep)) (dep-name (third dep))))
                     ((and (consp dep) (eq (first dep) :require)) nil)))
             (walk (system-name)
               (let ((key (string-downcase system-name)))
                 (unless (gethash key seen)
                   (setf (gethash key seen) t)
                   (let ((system (asdf:find-system key nil)))
                     (when system
                       (dolist (dep (asdf:system-depends-on system))
                         (let ((dep-name (dep-name dep)))
                           (when dep-name (walk dep-name))))))))))
      (walk name))
    (alexandria:hash-table-keys seen)))

(deftest no-ironclad-in-the-tool
  ;; owner rule: ironclad is too slow to load for a tool binary. #120: the
  ;; agent tool source too (ai-agent-protocol 0.25.3 dropped it)
  (dolist (system '("lisp-mcp" "lisp-mcp/http" "lisp-mcp/check" "lisp-mcp/agent"))
    (let ((closure (load-closure system)))
      (ok (< 3 (length closure)) (format nil "~A has a load closure" system))
      (ok (notany (lambda (name) (search "ironclad" name)) closure)
          (format nil "no ironclad in the load closure of ~A" system)))))

(deftest http-transport-runs-on-the-stack-server
  ;; #85: --transport http serves on http-server-backend-async, not hunchentoot
  (let ((closure (load-closure "lisp-mcp/http")))
    (ok (member "http-server-backend-async" closure :test #'string=) "the async backend is loaded")
    (ok (notany (lambda (name) (search "hunchentoot" name)) closure) "no hunchentoot")))

(deftest session-ids-need-no-secrets-backend
  (let ((secrets-protocol:*secrets-backend* nil))
    (let ((a (lisp-mcp::new-session-id)) (b (lisp-mcp::new-session-id)))
      (ok (= 48 (length a)))
      (ok (every (lambda (c) (digit-char-p c 16)) a))
      (ok (string/= a b)))))

(deftest sessions-own-their-images
  (with-project (root)
    (with-http-server (port root)
      (when (shell-or-skip)
        (let* ((a (client-caller (http-client port) 60))
               (b (client-caller (http-client port) 60)))
          (unwind-protect
               (progn
                 (ok (not (nth-value 1 (funcall a "repl-spawn" "backend" "shell" "name" "img"))))
                 (ok (not (nth-value 1 (funcall b "repl-spawn" "backend" "shell" "name" "img")))
                     "the same name in another session is another image")
                 (funcall a "repl-eval" "connection" "img" "code" "MARK=from-a")
                 (funcall b "repl-eval" "connection" "img" "code" "MARK=from-b")
                 (ok (search "from-a" (funcall a "repl-eval" "connection" "img" "code" "echo $MARK")))
                 (ok (search "from-b" (funcall b "repl-eval" "connection" "img" "code" "echo $MARK")))
                 ;; the default connection is per session too
                 (ok (search "from-a" (funcall a "repl-eval" "code" "echo $MARK")))
                 (let ((listed (funcall a "repl-list")))
                   (ok (search "img" listed))
                   (ok (search "Other sessions" listed) "repl-list shows other sessions' images")
                   (ok (search "live" listed)))
                 ;; a session cannot disconnect another's image by its name: it has its own
                 (funcall a "repl-disconnect" "connection" "img")
                 (ok (search "from-b" (funcall b "repl-eval" "connection" "img" "code" "echo $MARK"))
                     "b's image survives a's disconnect"))
            (ignore-errors (funcall a "repl-disconnect" "connection" "img"))
            (ignore-errors (funcall b "repl-disconnect" "connection" "img"))))))))

;;; #122: with two sessions holding the name, the hint names LABEL/NAME.
(deftest unknown-connection-hint-names-what-adopt-takes
  (flet ((report (others)
           (princ-to-string (make-condition 'lisp-mcp::unknown-connection :name "img" :elsewhere others))))
    (ok (search "Session s2 has one: repl-connect adopt=img takes it over" (report '("s2"))))
    (let ((two (report '("s2" "s3"))))
      (ok (search "Sessions s2, s3 have one: repl-connect adopt=s2/img or adopt=s3/img takes one over" two) two))))

(deftest a-new-session-adopts-its-image
  (with-project (root)
    (with-http-server (port root)
      (when (shell-or-skip)
        (let ((old (client-caller (http-client port) 60))
              (new (client-caller (http-client port) 60)))
          (unwind-protect
               (progn
                 (funcall old "repl-spawn" "backend" "shell" "name" "kept")
                 (funcall old "repl-eval" "connection" "kept" "code" "MARK=still-here")
                 ;; a reconnect is a new MCP session: the image is not its own yet
                 (ok (nth-value 1 (funcall new "repl-eval" "connection" "kept" "code" "echo $MARK"))
                     "another session's image is not addressed by name")
                 (ok (search "kept" (funcall new "repl-list")) "but it is listed, with its session")
                 (multiple-value-bind (text error) (funcall new "repl-connect" "adopt" "kept")
                   (ok (not error) text))
                 (ok (search "still-here" (funcall new "repl-eval" "connection" "kept" "code" "echo $MARK"))
                     "adopted: the same image")
                 (ok (nth-value 1 (funcall old "repl-eval" "connection" "kept" "code" "echo $MARK"))
                     "the old session no longer has it"))
            (ignore-errors (funcall new "repl-disconnect" "connection" "kept"))
            (ignore-errors (funcall old "repl-disconnect" "connection" "kept"))))))))

;;; #155: an adopted connection keeps its entry: language, trace entries, dead mark.
(deftest adopted-connection-keeps-its-entry
  (with-project (root)
    (when (shell-or-skip)
      (call "repl-spawn" "backend" "shell" "name" "img")
      (let* ((state (lisp-mcp::server-state *server*))
             (lisp-mcp::*state* state)
             (conn (lisp-mcp::find-connection "img" state))
             (language (lisp-mcp::connection-language conn))
             (other (lisp-mcp::find-space state "other-session" :create t)))
        (unwind-protect
             (progn
               (lisp-mcp::note-trace "img" "traced call")
               (ok (lisp-mcp::connection-died "img" conn "gone for the test"))
               (let ((lisp-mcp::*space* other))
                 (multiple-value-bind (adopted name) (lisp-mcp::adopt-connection "img" :new-name "kept")
                   (ok (eq adopted conn))
                   (ok (equal "kept" name))
                   (ok (equal "kept" (lisp-mcp::registered-name conn)))
                   (ok (eq language (lisp-mcp::connection-language conn)) "language kept")
                   (ok (equal '("traced call") (lisp-mcp::take-trace "kept")) "trace entries kept")
                   (ok (equal "gone for the test" (lisp-mcp::connection-dead-reason "kept")) "dead mark kept")))
               (ok (null (lisp-mcp::connection-named "img")) "the first session no longer has it"))
          (ignore-errors (lisp-mcp::disconnect-connection conn :kill t)))))))

(defun end-session (port client)
  "DELETE CLIENT's MCP session, as a client does when it goes away."
  (raw-http port "DELETE" "/mcp"
            :headers `(("Host" . ,(format nil "127.0.0.1:~D" port))
                       ("Authorization" . ,(format nil "Bearer ~A" *test-token*))
                       ("Mcp-Session-Id" . ,(mcp-backend-streamable-http:transport-session-id
                                             (mcp:mcp-client-transport client))))))

(deftest ended-sessions-keep-their-images
  (with-project (root)
    (when (shell-or-skip)
      ;; no timeout: kept, listed as ended, adoptable
      (with-http-server (port root)
        (let* ((old-client (http-client port))
               (old (client-caller old-client 60))
               (new (client-caller (http-client port) 60)))
          (funcall old "repl-spawn" "backend" "shell" "name" "left")
          (ok (eql 204 (end-session port old-client)) "the old session ends")
          (unwind-protect
               (progn
                 (ok (search "ended" (funcall new "repl-list")) "listed as ended")
                 (ok (not (nth-value 1 (funcall new "repl-connect" "adopt" "left"))))
                 (ok (search "pid" (funcall new "repl-list"))))
            (ignore-errors (funcall new "repl-disconnect" "connection" "left"))))))))

(defun image-gone-p (process seconds)
  "True once PROCESS has ended, within SECONDS."
  (loop repeat (* 10 seconds)
        unless (process-protocol:process-alive-p process) return t
        do (sleep 0.1)))

(defun session-process (name)
  "The process of the image NAME, whichever session of the server holds it."
  (loop for space in (lisp-mcp::all-spaces lisp-mcp:*state*)
        do (let ((lisp-mcp::*space* space))
             (loop for (n . c) in (lisp-mcp:connections-snapshot :state lisp-mcp:*state*)
                   when (equal n name) do (return-from session-process (repl-protocol:connection-process c))))))

(deftest orphans-are-stopped-without-a-request
  ;; #219: once the clients are gone nobody asks; the server looks by itself
  (with-project (root)
    (when (shell-or-skip)
      (let ((lisp-mcp::*session-sweep-seconds* 0.2))
        (with-http-server (port root :orphan-timeout 0)
          (let* ((client (http-client port))
                 (caller (client-caller client 60)))
            (funcall caller "repl-spawn" "backend" "shell" "name" "left")
            (let ((process (session-process "left")))
              (ok process)
              (sleep 1.5)
              (ok (process-protocol:process-alive-p process) "a live session keeps its image")
              (end-session port client)
              (ok (image-gone-p process 10) "stopped, and no request came"))
            (let ((new (client-caller (http-client port) 60)))
              (ok (not (search "left" (funcall new "repl-list"))))
              (ok (nth-value 1 (funcall new "repl-connect" "adopt" "left"))))))))))

(deftest an-orphan-with-a-running-job-stays
  ;; #219: work that was left to run is not cut off, unless it runs for very long
  (with-project (root)
    (when (shell-or-skip)
      (let ((lisp-mcp::*session-sweep-seconds* 0.2) (busy lisp-mcp::*busy-orphan-seconds*))
        (with-http-server (port root :orphan-timeout 0)
          (let* ((client (http-client port))
                 (caller (client-caller client 60)))
            (funcall caller "repl-spawn" "backend" "shell" "name" "left")
            (let ((process (session-process "left")))
              (funcall caller "repl-eval" "code" "sleep 60" "timeout" 1)
              (end-session port client)
              (ok (not (image-gone-p process 3)) "its job still runs")
              (unwind-protect
                   (progn (setf lisp-mcp::*busy-orphan-seconds* 0)
                     (ok (image-gone-p process 10) "not for ever"))
                (setf lisp-mcp::*busy-orphan-seconds* busy)))))))))

(deftest the-instructions-tell-when-images-are-stopped
  ;; #219: a client learns the time this server was started with
  (with-project (root)
    (flet ((instructions (tools &rest serve-args)
             (let* ((*server* (lisp-mcp:make-lisp-mcp-server :root root :tools tools))
                    (handle (apply #'lisp-mcp:serve-http *server* :port (free-port) :token *test-token* serve-args)))
               (unwind-protect (mcp:mcp-server-instructions *server*)
                 (http-server-protocol:stop handle)))))
      (ok (search "4 hours after the last call" (instructions "image" :orphan-timeout 14400)))
      (ok (search " 1 hour after the last call" (instructions "image" :orphan-timeout 3600)))
      (ok (search " 90 seconds after the last call" (instructions "image" :orphan-timeout 90)))
      (ok (not (search "LAST" (instructions "image"))) "no timeout: nothing to tell")
      (ok (not (search "LAST" (instructions "code" :orphan-timeout 14400))) "nor without image tools"))))

(deftest a-blocked-eval-does-not-stall-another-session
  (with-project (root)
    (write-project-file root "src/demo.lisp" *demo*)
    (with-http-server (port root)
      (when (shell-or-skip)
        (let ((a (client-caller (http-client port) 60))
              (b (client-caller (http-client port) 60)))
          (funcall a "repl-spawn" "backend" "shell" "name" "slow")
          (unwind-protect
               (let* ((slow (bt2:make-thread (lambda () (with-async-http ()
                                                          (funcall a "repl-eval" "connection" "slow" "code" "sleep 6; echo woke" "timeout" 30)))
                                             :name "lisp-mcp test slow eval")))
                 (sleep 1)
                 (destructuring-bind (text error seconds)
                     (timed b "source-read" "path" "src/demo.lisp" "locator" "defun caller")
                   (ok (and (not error) (search "(defun caller" text)) text)
                   (ok (< seconds 3) (format nil "source-read answered in ~,2F s while an eval blocks" seconds)))
                 (ok (search "woke" (bt2:join-thread slow))))
            (ignore-errors (funcall a "repl-disconnect" "connection" "slow"))))))))

(defun raw-http (port method path &key headers (body ""))
  "One request with a plain socket; HEADERS an alist. → the status code, the
response header lines (strings, without CR), and the body's text."
  (let ((socket (usocket:socket-connect "127.0.0.1" port :element-type 'character :timeout 30))
        (crlf (coerce '(#\Return #\Newline) 'string)))
    (unwind-protect
         (let ((stream (usocket:socket-stream socket)))
           (format stream "~A ~A HTTP/1.1~A" method path crlf)
           (loop for (k . v) in (append headers
                                        `(("Content-Type" . "application/json")
                                          ("Accept" . "application/json, text/event-stream")
                                          ("Content-Length" . ,(princ-to-string (length body)))
                                          ("Connection" . "close")))
                 do (format stream "~A: ~A~A" k v crlf))
           (format stream "~A~A" crlf body)
           (finish-output stream)
           (let ((status-line (read-line stream nil "")))
             (values (parse-integer status-line :start (1+ (position #\Space status-line)) :junk-allowed t)
                     (loop for line = (string-right-trim '(#\Return) (read-line stream nil ""))
                           until (string= line "")
                           collect line)
                     (with-output-to-string (text)
                       (loop for char = (read-char stream nil)
                             while char do (write-char char text))))))
      (usocket:socket-close socket))))

(deftest nothing-unasked-reaches-an-http-client
  ;; #117 over HTTP: a job that outlives its timeout, image output, a dying image
  (with-project (root)
    (with-http-server (port root)
      (when (shell-or-skip)
        (let* ((sent '())
               (c (client-caller (http-client port :notification-hook
                                              (lambda (client method params)
                                                (declare (ignore client params))
                                                (push method sent)))
                                 60)))
          (funcall c "repl-spawn" "backend" "shell" "name" "q")
          (unwind-protect
               (let ((job (job-id-in (funcall c "repl-eval" "connection" "q" "code" "sleep 2; echo done" "timeout" 1))))
                 (ok job)
                 (funcall c "repl-eval" "connection" "q" "code" "(sleep 1; echo later) &")
                 (sleep 3)
                 (ok (search "done" (funcall c "job-wait" "id" job "timeout" 30)))
                 (funcall c "repl-list")
                 (ok (null (remove "notifications/tools/list_changed" sent :test #'string=))
                     (format nil "no unasked notifications; got ~{~A~^, ~}" sent)))
            (ignore-errors (funcall c "repl-disconnect" "connection" "q"))))))))

(deftest server-log-takes-an-absolute-native-path
  ;; #123: --log is a native path; on Windows C:\...\server.log was read as a
  ;; Unix namestring (relative "C:") and merged with the current directory
  (with-project (root)
    (let* ((file (merge-pathnames "logs/server.log" root))
           (lisp-mcp::*server-log* nil)
           (*error-output* *error-output*)
           (*trace-output* *trace-output*)
           (stream (lisp-mcp::open-server-log (uiop:native-namestring file))))
      (unwind-protect
           (progn
             (format stream "hello~%")
             (finish-output stream)
             (ok (probe-file file))
             (ok (eq stream lisp-mcp::*server-log*)))
        (close stream)))))

(deftest main-serves-code-and-image-endpoints
  ;; MAIN over HTTP: /mcp has every tool; /code and /image the two presets, so a
  ;; client keeps its two server names on one process
  (with-project (root)
    (let* ((port (free-port))
           (thread (bt2:make-thread
                    (lambda ()
                      (lisp-mcp:main :args (list "--transport" "http" "--port" (princ-to-string port)
                                                 "--token-file" (namestring (write-project-file root "token" *test-token*))
                                                 "--root" (namestring root))))
                    :name "lisp-mcp main, endpoints")))
      (unwind-protect
           (with-async-http ()
             (loop repeat 200 until lisp-mcp::*http-server* do (sleep 0.05))
             (flet ((names (path)
                      (mapcar #'mcp:mcp-tool-name (mcp:list-tools (http-client port :path path)))))
               (let ((all (names "/mcp")) (code (names "/code")) (image (names "/image")))
                 (ok (and (member "source-read" all :test #'string=) (member "repl-eval" all :test #'string=)))
                 (ok (and (member "source-read" code :test #'string=) (not (member "repl-eval" code :test #'string=))))
                 (ok (and (member "repl-eval" image :test #'string=) (not (member "source-read" image :test #'string=)))))))
        (alexandria:when-let ((server lisp-mcp::*http-server*))
          (http-server-protocol:stop server))
        (bt2:join-thread thread)))))

(deftest the-guard-refuses-strangers
  (with-project (root)
    (with-http-server (port root)
      (let ((init (legacy-initialize 1))
            (host (format nil "127.0.0.1:~D" port))
            (bearer (format nil "Bearer ~A" *test-token*)))
        (ok (eql 200 (raw-http port "POST" "/mcp" :body init
                                                  :headers `(("Host" . ,host) ("Authorization" . ,bearer))))
            "loopback Host with the token")
        (ok (eql 401 (raw-http port "POST" "/mcp" :body init :headers `(("Host" . ,host))))
            "no token")
        (ok (eql 401 (raw-http port "POST" "/mcp" :body init
                                                  :headers `(("Host" . ,host) ("Authorization" . "Bearer wrong"))))
            "a wrong token")
        (ok (eql 403 (raw-http port "POST" "/mcp" :body init
                                                  :headers `(("Host" . ,(format nil "evil.example:~D" port))
                                                             ("Authorization" . ,bearer))))
            "a foreign Host (DNS rebinding)")
        (ok (eql 403 (raw-http port "POST" "/mcp" :body init
                                                  :headers `(("Host" . ,host) ("Origin" . "http://evil.example")
                                                             ("Authorization" . ,bearer))))
            "a foreign Origin")
        (ok (eql 200 (raw-http port "GET" "/health" :headers `(("Host" . ,host))))
            "health answers without the token")))))

(deftest the-guard-runs-before-the-root-check
  ;; #195: a page with a rebound name must not learn which directories exist
  (with-project (root)
    (flet ((answer (port dir &rest headers)
             (multiple-value-bind (status lines body)
                 (raw-http port "POST" "/mcp" :body (legacy-initialize 1)
                                              :headers `(,@headers ("Lisp-Mcp-Root" . ,dir)))
               (declare (ignore lines))
               (list status body)))
           (stranger (port) `("Host" . ,(format nil "evil.example:~D" port)))
           (local (port) `("Host" . ,(format nil "127.0.0.1:~D" port))))
      (let ((there (uiop:native-namestring root))
            (missing (uiop:native-namestring (merge-pathnames "no-such-dir/" root)))
            (evil '("Origin" . "http://evil.example")))
        (testing "no token"
          (let ((*test-token* nil))
            (with-http-server (port root)
              (let ((refused (answer port there (stranger port))))
                (ok (eql 403 (first refused)))
                (ok (equal refused (answer port missing (stranger port))) "a foreign Host"))
              (let ((refused (answer port there (local port) evil)))
                (ok (eql 403 (first refused)))
                (ok (equal refused (answer port missing (local port) evil)) "a foreign Origin"))
              (ok (eql 200 (first (answer port there (local port)))) "a local caller is served")
              (ok (search "Lisp-Mcp-Root" (second (answer port missing (local port))))
                  "and is told about a wrong root"))))
        (testing "with a token"
          (with-http-server (port root)
            (ok (eql 403 (first (answer port there (stranger port)))) "the guard, then the token")
            (let ((refused (answer port there (local port))))
              (ok (eql 401 (first refused)))
              (ok (equal refused (answer port missing (local port)))
                  "without the token"))))))))

(deftest the-token-check-is-the-transport-authenticator
  ;; #177: mcp-backend-streamable-http's :authenticate checks the token
  (with-project (root)
    (with-http-server (port root)
      (let ((init (legacy-initialize 1))
            (host (format nil "127.0.0.1:~D" port))
            (bearer (format nil "Bearer ~A" *test-token*)))
        (multiple-value-bind (status lines)
            (raw-http port "POST" "/mcp" :body init :headers `(("Host" . ,host)))
          (ok (eql 401 status) "no token")
          (ok (member "www-authenticate: bearer" lines :test #'string-equal)
              (format nil "401 says WWW-Authenticate: Bearer: ~S" lines)))
        (ok (eql 401 (raw-http port "POST" "/nowhere" :body init :headers `(("Host" . ,host))))
            "an unknown path without the token is 401: routes only for callers with the token")
        (ok (eql 404 (raw-http port "POST" "/nowhere" :body init
                                                      :headers `(("Host" . ,host) ("Authorization" . ,bearer))))
            "an unknown path with the token is 404")
        (ok (eql 401 (raw-http port "POST" "/mcp" :body init
                                                  :headers `(("Host" . ,host) ("Authorization" . ,*test-token*))))
            "the token without Bearer")))))

(deftest no-oauth-here
  ;; #190: a client that got a 401 looks for OAuth metadata and registers
  ;; itself. A 401 there too left it in that state; 404 says there is no OAuth.
  (with-project (root)
    (with-http-server (port root)
      (let ((headers `(("Host" . ,(format nil "127.0.0.1:~D" port)))))
        (dolist (path '("/.well-known/oauth-protected-resource"
                        "/.well-known/oauth-protected-resource/code"
                        "/.well-known/oauth-authorization-server"
                        "/.well-known/openid-configuration"))
          (ok (eql 404 (raw-http port "GET" path :headers headers)) path))
        (ok (eql 404 (raw-http port "POST" "/register" :headers headers :body "{}"))
            "dynamic client registration")))))

;;; #192: a server's end leaves its reason in the log.

(defun call-with-server-log (function)
  "Call FUNCTION with *SERVER-LOG* a string stream. → what was logged."
  (with-output-to-string (log)
    (let ((lisp-mcp::*server-log* log))
      (funcall function))))

(deftest a-taken-port-is-one-line
  (with-project (root)
    (with-http-server (port root)
      (let ((e (handler-case
                   (progn (http-server-protocol:stop
                           (lisp-mcp:serve-http (lisp-mcp:make-lisp-mcp-server :root root)
                                                :port port :token *test-token*))
                     nil)
                 (error (e) e))))
        (ok (typep e 'lisp-mcp::cannot-listen) (princ-to-string (type-of e)))
        (let ((text (princ-to-string e)))
          (ok (search (format nil "cannot listen on 127.0.0.1:~D" port) text) text)
          (ok (not (find #\Newline text)) "one line"))))))

(deftest an-unhandled-condition-is-logged
  #+sbcl
  (let* ((passed-on nil)
         (sb-ext:*invoke-debugger-hook* (lambda (c hook) (declare (ignore hook)) (setf passed-on c)))
         (condition (make-condition 'simple-error :format-control "boom ~D" :format-arguments '(42)))
         (text (call-with-server-log
                (lambda ()
                  (lisp-mcp::log-unhandled-conditions)
                  (funcall sb-ext:*invoke-debugger-hook* condition nil)))))
    (ok (search "unhandled SIMPLE-ERROR" text) text)
    (ok (search "boom 42" text))
    (ok (eq condition passed-on) "then the hook that was there runs"))
  #-sbcl (skip "SBCL's debugger hook"))

(deftest a-normal-end-is-logged
  (with-project (root)
    (let* ((port (free-port))
           (server (lisp-mcp:serve-http (lisp-mcp:make-lisp-mcp-server :root root)
                                        :port port :token *test-token*))
           (text (call-with-server-log
                  (lambda ()
                    (http-server-protocol:stop server)
                    (lisp-mcp::wait-for-http-server server :poll 0.05)))))
      (ok (search "server ended: " text) text))))

(deftest edits-stay-in-the-session-root
  (with-project (root)
    (write-project-file root "outside.lisp" "(defun outside () 1)")
    (write-project-file root "ws/inside.lisp" "(defun inside () 2)")
    (with-http-server (port root)
      (let ((c (client-caller (http-client port :root (merge-pathnames "ws/" root)) 60)))
        (ok (search "defun inside" (funcall c "source-read" "path" "inside.lisp" "locator" "defun inside"))
            "relative paths resolve in the session root")
        (multiple-value-bind (text error) (funcall c "source-read" "path" "../outside.lisp" "locator" "defun outside")
          (ok error)
          (ok (search "outside the project root" text)))
        (multiple-value-bind (text error)
            (apply c "edit" (edit-args (list "path" (uiop:native-namestring (merge-pathnames "outside.lisp" root))
                                             "op" "replace" "locator" "defun outside" "code" "(defun outside () 3)")))
          (ok error "an edit outside the session root is refused")
          (ok (search "outside the project root" text))))
      (ok (eql 403 (raw-http port "POST" "/mcp" :body (legacy-initialize 1)
                                                :headers `(("Host" . ,(format nil "127.0.0.1:~D" port))
                                                           ("Authorization" . ,(format nil "Bearer ~A" *test-token*))
                                                           ("Lisp-Mcp-Root" . "/"))))
          "a session root outside the server root is refused"))))

(deftest edits-keep-non-ascii-code
  ;; #132: the Hunchentoot backend read request bodies as Latin-1, so code with
  ;; a non-ASCII character reached the file as mojibake.
  (with-project (root)
    (write-project-file root "marks.lisp" "(defun mark () 1)")
    (with-http-server (port root)
      (let* ((c (client-caller (http-client port :root root) 60))
             (text (map 'string #'code-char '(10003 32 215 32 1103)))
             (code (format nil "(defun mark () ~S)" text)))
        (multiple-value-bind (reply error)
            (apply c "edit" (edit-args (list "path" "marks.lisp" "op" "replace"
                                             "locator" "defun mark" "code" code)))
          (ng error reply))
        (ok (search text (uiop:read-file-string (merge-pathnames "marks.lisp" root)
                                                :external-format :utf-8))
            "the file holds the characters sent")))))

(defun root-status (port dir)
  "HTTP status of an initialize whose Lisp-Mcp-Root is DIR."
  (raw-http port "POST" "/mcp" :body (legacy-initialize 1)
                               :headers `(("Host" . ,(format nil "127.0.0.1:~D" port))
                                          ("Authorization" . ,(format nil "Bearer ~A" *test-token*))
                                          ("Lisp-Mcp-Root" . ,(uiop:native-namestring dir)))))

(deftest several-roots-bound-the-server
  ;; #127: --root given more than once. The first is the default root; a
  ;; Lisp-Mcp-Root inside any of them is accepted (Windows: a project on
  ;; another drive than $HOME); one outside all of them is refused.
  (with-project (root)
    (write-project-file root "a/in-a.lisp" "(defun in-a () 1)")
    (write-project-file root "b/ws/in-b.lisp" "(defun in-b () 2)")
    (write-project-file root "c/in-c.lisp" "(defun in-c () 3)")
    (let* ((port (free-port))
           (thread (bt2:make-thread
                    (lambda ()
                      (lisp-mcp:main :args (list "--transport" "http" "--port" (princ-to-string port)
                                                 "--token-file" (namestring (write-project-file root "token" *test-token*))
                                                 "--root" (namestring (merge-pathnames "a/" root))
                                                 "--root" (namestring (merge-pathnames "b/" root)))))
                    :name "lisp-mcp main, several roots")))
      (unwind-protect
           (with-async-http ()
             (loop repeat 200 until lisp-mcp::*http-server* do (sleep 0.05))
             (let ((plain (client-caller (http-client port) 60))
                   (in-b (client-caller (http-client port :root (merge-pathnames "b/ws/" root)) 60)))
               (ok (search "defun in-a" (funcall plain "source-read" "path" "in-a.lisp" "locator" "defun in-a"))
                   "no Lisp-Mcp-Root: the first root")
               (ok (search "defun in-b" (funcall in-b "source-read" "path" "in-b.lisp" "locator" "defun in-b"))
                   "a session root inside the second root"))
             (ok (eql 200 (root-status port (merge-pathnames "b/" root))) "the second root itself")
             (ok (eql 403 (root-status port (merge-pathnames "c/" root))) "a directory inside neither root")
             (ok (eql 403 (root-status port root)) "the roots' common parent"))
        (alexandria:when-let ((server lisp-mcp::*http-server*))
          (http-server-protocol:stop server))
        (bt2:join-thread thread)))))

(deftest make-lisp-mcp-server-takes-a-list-of-roots
  ;; #127: the Lisp API behind --root: :root is a directory or a list of them
  (with-project (root)
    (write-project-file root "a/in-a.lisp" "(defun in-a () 1)")
    (write-project-file root "b/in-b.lisp" "(defun in-b () 2)")
    (write-project-file root "c/in-c.lisp" "(defun in-c () 3)")
    (let* ((server (lisp-mcp:make-lisp-mcp-server :root (list (merge-pathnames "a/" root) (merge-pathnames "b/" root))))
           (port (free-port))
           (handle (lisp-mcp:serve-http server :port port :token *test-token*)))
      (unwind-protect
           (with-async-http ()
             (ok (eql 200 (root-status port (merge-pathnames "a/" root))) "the first root")
             (ok (eql 200 (root-status port (merge-pathnames "b/" root))) "the second root")
             (ok (eql 403 (root-status port (merge-pathnames "c/" root))) "neither"))
        (http-server-protocol:stop handle)))))
