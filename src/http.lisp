(in-package #:lisp-mcp)

;;; #118: one long-lived server over Streamable HTTP for every client session.
;;; Loaded with lisp-mcp/http. See the README section "One server for every
;;; session".

(defun request-header (env name)
  "Header NAME (lower case) of Clack request ENV, or NIL."
  (let ((headers (getf env :headers)))
    (and (hash-table-p headers) (values (gethash name headers)))))

(defun requested-root (env state)
  "→ (values root ok): the directory ENV's Lisp-Mcp-Root header names, NIL when
there is none; OK false when it is not an existing directory inside one of
STATE's roots (#127)."
  (let ((value (request-header env "lisp-mcp-root")))
    (if (or (null value) (string= value ""))
        (values nil t)
        (let* ((path (ignore-errors (uiop:parse-native-namestring value :ensure-directory t)))
               (dir (and path (uiop:absolute-pathname-p path) (uiop:directory-exists-p path)))
               (true (and dir (ignore-errors (truename dir)))))
          (if (and true (some (lambda (bound) (uiop:subpathp true bound)) (state-roots state)))
              (values (uiop:ensure-directory-pathname true) t)
              (values nil nil))))))

(defvar *session-sweep-seconds* 60
  "#219: seconds between two looks for ended sessions; read when a server starts.")

(defvar *busy-orphan-seconds* (* 24 3600)
  "#219: seconds an image of an ended session may go on with a job that runs,
whatever the orphan timeout.")

(defun busy-connections (state)
  "The connections a job of STATE runs on now."
  (loop for job in (bt2:with-lock-held ((state-lock state)) (copy-list (state-jobs state)))
        when (and (job-running-p job) (job-connection job))
          collect (job-connection job)))

(defun sweep-session-spaces (state orphan-timeout)
  "#118: forget the spaces of ended sessions that hold no connection; with
ORPHAN-TIMEOUT, stop the images of an ended session idle that long first. #219:
one with a running job is left to it, up to *BUSY-ORPHAN-SECONDS*. #220: one on
disk stays (PRUNE-SAVED-IMAGES)."
  (let ((now (get-universal-time))
        (busy (and orphan-timeout (busy-connections state))))
    (dolist (space (all-spaces state))
      (when (and (space-key space) (not (space-live-p space :state state)))
        (let ((*space* space)
              (idle (- now (space-last-seen space))))
          (when (and orphan-timeout (> idle orphan-timeout))
            (loop for (name . c) in (connections-snapshot :state state)
                  unless (or (saved-entry name :state state)
                             (and (member c busy) (<= idle *busy-orphan-seconds*)))
                    do (server-log "stopping ~A of ended session ~A (not adopted in ~D s)"
                                   name (space-label space) idle)
                       (ignore-errors (disconnect-connection c :kill t))
                       (remove-connection name :state state)))
          (when (zerop (bt2:with-lock-held ((state-lock state))
                         (hash-table-count (space-entries space))))
            (bt2:with-lock-held ((state-spaces-lock state))
              (remhash (space-key space) (state-spaces state)))))))))

(defun start-session-sweeper (http-server endpoints orphan-timeout save-idle image-directory)
  "#219: a thread that sweeps the sessions of ENDPOINTS, ((path . state) …),
while HTTP-SERVER runs, as no request may come any more once the clients are
gone. #220: with SAVE-IDLE it first writes idle images to IMAGE-DIRECTORY."
  (let ((interval *session-sweep-seconds*) (log *server-log*))
    (flet ((due () (+ (get-internal-real-time) (* interval internal-time-units-per-second)))
           (sweep (path state)
             (when save-idle (sweep-idle-images state save-idle image-directory path))
             (sweep-session-spaces state orphan-timeout)))
      (bt2:make-thread
       (lambda ()
         (let ((*server-log* log))
           (loop with next = (due)
                 while (http-server-protocol:running-p http-server)
                 do (sleep (min interval 0.5))
                    (when (>= (get-internal-real-time) next)
                      (loop for (path . state) in endpoints
                            do (let ((*state* state))
                                 (handler-case (sweep path state)
                                   (error (e) (server-log "session sweep failed: ~A" e)))))
                      (setf next (due))))))
       :name "lisp-mcp session sweep"))))

(defun oauth-path-p (path)
  "#190: a path an MCP client asks for after a 401, looking for OAuth: metadata
(/.well-known/…) or its default registration endpoint."
  (or (string= path "/register")
      (alexandria:starts-with-subseq "/.well-known/" path)))

(defun answer-http-request (env endpoints authenticate)
  "The token, then the endpoint of the path, then the root header, then that
endpoint's MCP app with its server and state bound. AUTHENTICATE (#177): the
endpoints' :AUTHENTICATE function, or NIL. It runs here too, so only a caller
with the token learns which paths and roots exist."
  (let ((endpoint (find (or (getf env :path-info) "/") endpoints :key #'first :test #'string=)))
    (cond ((oauth-path-p (or (getf env :path-info) "/"))
           (list 404 '(:content-type "text/plain")
                 (list (format nil "No OAuth here: this server takes a static bearer token, which `lisp-mcp.sh server headers` (Windows: lisp-mcp.ps1) prints for the client's headersHelper.~%"))))
          ((and authenticate (null (funcall authenticate env)))
           '(401 (:content-type "text/plain" :www-authenticate "Bearer")
             ("Authorization: Bearer <token> required")))
          ((null endpoint)
           (list 404 '(:content-type "text/plain")
                 (list (format nil "No endpoint here; try ~{~A~^, ~}" (mapcar #'first endpoints)))))
          (t
           (destructuring-bind (path server app) endpoint
             (declare (ignore path))
             (let* ((*server* server) (*state* (server-state server)) (state *state*))
               (multiple-value-bind (root ok) (requested-root env state)
                 (if (not ok)
                     '(403 (:content-type "text/plain") ("Lisp-Mcp-Root is not a directory inside the server's roots"))
                     (let* ((*request-root* root)
                            (response (funcall app env))
                            (session (request-header env "mcp-session-id")))
                       ;; #118: a DELETE ends the client's session; its images are kept as an orphan's
                       (when (and session (eq (getf env :request-method) :delete) (eql 204 (first response)))
                         (alexandria:when-let ((space (find-space state session)))
                           (setf (space-ended space) t)))
                       response)))))))))

(defun http-app (endpoints authenticate)
  "The server's Clack app: health for anyone, then the Host / Origin guard, then
ANSWER-HTTP-REQUEST. #195: a page with a rebound name gets the guard's 403 and
nothing else, so it cannot learn which paths and directories exist."
  (let ((guarded (middleware-cors:wrap-origin-guard
                  (lambda (env)
                    (answer-http-request env endpoints authenticate)))))
    (lambda (env)
      (if (and (eq (getf env :request-method) :get) (equal (getf env :path-info) "/health"))
          (list 200 '(:content-type "text/plain") (list (format nil "lisp-mcp ~A~%" *version*)))
          (funcall guarded env)))))

(defun new-session-id ()
  "A session id: 24 CSPRNG octets (crypto-protocol:generate-key, OpenSSL's
RAND_bytes through cl-stack-ssl) as 48 hex digits. The transport's default
needs a secrets-protocol backend, and the only one is ironclad's."
  (format nil "~(~{~2,'0x~}~)" (coerce (crypto-protocol:generate-key :nbytes 24) 'list)))

(defun serve-http (servers &key (host "127.0.0.1") (port 7391) (path "/mcp") token
                             (session-timeout 3600) orphan-timeout save-idle image-directory)
  "Serve over Streamable HTTP on HOST:PORT. SERVERS: one server
(MAKE-LISP-MCP-SERVER), served at PATH, or endpoints ((path . server) …),
each its own server (its tool groups, its images). GET /health answers
\"lisp-mcp VERSION\". TOKEN (a string, or NIL for none): every MCP request
needs Authorization: Bearer TOKEN, else 401. A Lisp-Mcp-Root header narrows
the session's root (403 when it is not a directory inside the server's
root). Host / Origin are guarded (403); another path is 404.
SESSION-TIMEOUT: seconds an idle MCP session lives. ORPHAN-TIMEOUT: seconds
the images of an ended session wait to be adopted before they are stopped
(NIL: kept); a thread looks for them (#219). SAVE-IDLE (#220): seconds without
a call after which that thread writes an image to IMAGE-DIRECTORY (default: a
directory for lisp-mcp in the temporary one); the next call on it starts it
again. Images an earlier server left there can be adopted. → the
http-server-protocol server; HTTP-SERVER-PROTOCOL:STOP ends it."
  (check-type token (or null string))
  (check-type orphan-timeout (or null (real 0)))
  (check-type save-idle (or null (real 0)))
  (let* ((authenticate (and token (mcp-backend-streamable-http:bearer-authenticator
                                   (list (cons token :owner)))))
         (image-directory (and save-idle
                               (prepare-image-directory
                                (uiop:ensure-directory-pathname
                                 (or image-directory (merge-pathnames "lisp-mcp-images/" (uiop:temporary-directory)))))))
         (endpoints (loop for (path . server) in (if (listp servers) servers (list (cons path servers)))
                          do (setf (state-session-timeout (server-state server)) session-timeout
                                   (mcp:mcp-server-instructions server)
                                   (server-instructions :state (server-state server) :orphan-timeout orphan-timeout
                                                        :save-idle save-idle))
                             (when save-idle (offer-saved-images (server-state server) image-directory path))
                          collect (list path server
                                        (mcp-backend-streamable-http:make-mcp-app
                                         server :path path :session-timeout session-timeout
                                         :authenticate authenticate
                                         :session-id-function #'new-session-id))))
         (io (mapcar #'symbol-value *io-syntax-specials*))
         (app (http-app endpoints authenticate))
         (limits (list *max-output-lines* *max-output-chars* *default-verbose*))
         (http-server
           (handler-case
               (http-server-protocol:serve
                (lambda (env)
                  ;; a server thread starts with the standard printer settings (#90)
                  (progv *io-syntax-specials* io
                    (destructuring-bind (lines chars verbose) limits
                      (let ((*max-output-lines* lines) (*max-output-chars* chars) (*default-verbose* verbose))
                        (funcall app env)))))
                :host host :port port
                ;; #85: the stack's own HTTP/1.1 server (io-socket, event-backend-libuv)
                ;; unless the caller picked a backend
                :backend
                (or http-server-protocol:*http-server-backend*
                    (http-server-backend-async:make-async-backend)))
             (http-server-protocol:http-server-bind-error (e)
               (error 'cannot-listen :host host :port port :cause e)))))
    (start-session-sweeper http-server (loop for (path server) in endpoints collect (cons path (server-state server)))
                           orphan-timeout save-idle image-directory)
    http-server))
