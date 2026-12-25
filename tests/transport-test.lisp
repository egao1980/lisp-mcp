(in-package #:lisp-mcp/tests)

;;; The server end to end over its two transports, in process.

(defun request (id method params)
  (rpc-protocol:encode-request method params :id id))

(defun legacy-initialize (id)
  (request id "initialize" (mcp:json-object "protocolVersion" "2025-11-25"
                                            "capabilities" (mcp:json-object)
                                            "clientInfo" (mcp:json-object "name" "test" "version" "0"))))

(deftest stdio-end-to-end
  (with-project (root)
    (write-project-file root "src/demo.lisp" *demo*)
    (let* ((input (format nil "~{~A~%~}"
                          (list (legacy-initialize 1)
                                (rpc-protocol:encode-notification "notifications/initialized" (mcp:json-object))
                                (request 2 "tools/list" (mcp:json-object))
                                (request 3 "tools/call" (mcp:json-object
                                                         "name" "source-find-references"
                                                         "arguments" (mcp:json-object "symbol" "demo:frob")
                                                         "_meta" (mcp:json-object "progressToken" 9)))
                                (request 4 "resources/templates/list" (mcp:json-object)))))
           (out (make-string-output-stream)))
      (mcp:backend-mcp-serve (mcp-backend-stdio:make-stdio-mcp-backend) *server*
                             :input (make-string-input-stream input) :output out)
      (let* ((messages (with-input-from-string (s (get-output-stream-string out))
                         (loop for line = (read-line s nil) while line
                               collect (rpc-protocol:decode-message line))))
             (by-id (lambda (id) (find id messages :key (lambda (m) (gethash "id" m))))))
        (ok (equal "lisp-mcp" (gethash "name" (gethash "serverInfo" (gethash "result" (funcall by-id 1))))))
        (ok (equal (asdf:component-version (asdf:find-system "lisp-mcp"))
                   (gethash "version" (gethash "serverInfo" (gethash "result" (funcall by-id 1)))))
            "serverInfo reports the system's version")
        (let ((tools (gethash "tools" (gethash "result" (funcall by-id 2)))))
          (ok (>= (length tools) 16) "0.14.0: no connection, so the 16 tools that need none")
          (ok (find "edit" tools :key (lambda (h) (gethash "name" h)) :test #'equal)))
        (ok (search "references to DEMO:FROB"
                    (gethash "text" (elt (gethash "content" (gethash "result" (funcall by-id 3))) 0))))
        (ok (find-if (lambda (m) (and (equal (gethash "method" m) "notifications/progress")
                                      (eql 9 (gethash "progressToken" (gethash "params" m)))))
                     messages)
            "progress notifications reach the client")
        (ok (plusp (length (gethash "resourceTemplates" (gethash "result" (funcall by-id 4))))))))))

(defun http-headers (method name)
  (let ((h (make-hash-table :test #'equal)))
    (setf (gethash "host" h) "127.0.0.1"
          (gethash "accept" h) "application/json, text/event-stream"
          (gethash "mcp-protocol-version" h) "2025-11-25"
          (gethash "mcp-method" h) method)
    (when name (setf (gethash "mcp-name" h) name))
    h))

(defun http-call (app id method params &optional name)
  "POST one request to APP; → list of decoded SSE message payloads."
  (let ((response (funcall app (list :request-method :post :path-info "/"
                                     :content-type
                                     "application/json"
                                     :raw-body (request id method params)
                                     :headers (http-headers method name)))))
    (values (mapcar (lambda (chunk)
                      (rpc-protocol:decode-message
                       (sse-protocol:sse-event-data (sse-protocol:decode-sse-block chunk))))
                    (third response))
            (first response))))

(deftest http-end-to-end
  (with-project (root)
    (write-project-file root "src/demo.lisp" *demo*)
    (let ((app (mcp-backend-streamable-http:make-mcp-app *server*)))
      (multiple-value-bind (messages status) (http-call app 1 "tools/list" (mcp:json-object))
        (ok (eql 200 status))
        (ok (>= (length (gethash "tools" (gethash "result" (first messages)))) 16)))
      (let ((messages (http-call app 2 "tools/call"
                                 (mcp:json-object "name" "source-outline"
                                                  "arguments" (mcp:json-object "path" "src/demo.lisp"))
                                 "source-outline")))
        (ok (search "defun frob (x)"
                    (gethash "text" (elt (gethash "content" (gethash "result" (car (last messages)))) 0)))))
      ;; progress travels in the same SSE response, before the result
      (let ((messages (http-call app 3 "tools/call"
                                 (mcp:json-object "name" "source-find-references"
                                                  "arguments" (mcp:json-object "symbol" "demo:frob")
                                                  "_meta" (mcp:json-object "progressToken" "h"))
                                 "source-find-references")))
        (ok (equal "notifications/progress" (gethash "method" (first messages))))
        (ok (eql 3 (gethash "id" (car (last messages))))))
      (let ((messages (http-call app 4 "resources/read"
                                 (mcp:json-object "uri" "lisp-source:///src/demo.lisp")
                                 "lisp-source:///src/demo.lisp")))
        (ok (search "defun caller"
                    (gethash "text" (elt (gethash "contents" (gethash "result" (first messages))) 0))))))))

(defun free-port ()
  (let ((socket (usocket:socket-listen "127.0.0.1" 0 :reuse-address t)))
    (prog1 (usocket:get-local-port socket) (usocket:socket-close socket))))

(defun raw-http-post (port body &key (timeout 30))
  "POST BODY (ASCII JSON) to http://127.0.0.1:PORT/ with a plain socket; → the whole response text."
  (let ((socket (usocket:socket-connect "127.0.0.1" port :element-type 'character :timeout timeout))
        (crlf (coerce '(#\Return #\Newline) 'string)))
    (unwind-protect
         (let ((stream (usocket:socket-stream socket)))
           (format stream "POST /mcp HTTP/1.1~AHost: 127.0.0.1:~D~AContent-Type: application/json~AAccept: application/json, text/event-stream~AContent-Length: ~D~AConnection: close~A~A~A"
                   crlf port crlf crlf crlf (length body) crlf crlf crlf body)
           (finish-output stream)
           (with-output-to-string (out)
             (loop for line = (read-line stream nil) while line
                   do (write-line line out))))
      (usocket:socket-close socket))))

(deftest http-main-keeps-serving
  ;; lisp-mcp#45: MAIN with --transport http returned as soon as the listener
  ;; ran, so a saved executable or the .ros script exited at once
  (with-project (root)
    (let* ((port (free-port))
           (returned nil)
           (thread (bt2:make-thread
                    (lambda ()
                      (lisp-mcp:main :args (list "--transport" "http" "--port" (princ-to-string port) "--no-token"
                                                 "--root" (namestring root)))
                      (setf returned t))
                    :name "lisp-mcp main over http")))
      (unwind-protect
           (progn
             (loop repeat 200 until lisp-mcp::*http-server* do (sleep 0.05))
             (ok lisp-mcp::*http-server* "MAIN started the HTTP server")
             (sleep 1)
             (ok (not returned) "MAIN keeps running while the server runs")
             (ok (search "serverInfo" (raw-http-post port (legacy-initialize 1)))
                 "initialize is answered over HTTP")
             (http-server-protocol:stop lisp-mcp::*http-server*)
             (loop repeat 100 until returned do (sleep 0.05))
             (ok returned "MAIN returns once the server stops"))
        (when (bt2:thread-alive-p thread)
          (alexandria:when-let ((server lisp-mcp::*http-server*))
            (http-server-protocol:stop server))
          (bt2:join-thread thread))))))

;;; #116: Ctrl-C (SIGINT) stops MAIN over http on every Lisp process-protocol
;;; covers: the child serves, gets SIGINT and exits.
#-windows
(deftest http-main-stops-on-sigint
  (if (not (process-protocol:user-interrupt-supported-p))
      (skip "process-protocol has no user interrupt on this Lisp")
      (with-project (root)
        (let* ((port (free-port))
               (command (server-child-command root "--transport" "http" "--port" (princ-to-string port) "--no-token")))
          (if (null command)
              (skip "this Lisp cannot start itself (current-lisp-command)")
              (let* ((process-protocol:*process-backend* (or process-protocol:*process-backend*
                                                             (process-backend-uiop:use-uiop-process-backend)))
                     (log (merge-pathnames "server-stderr.log" root))
                     (p (process-protocol:launch command :directory root :output log :error-output log)))
                (unwind-protect
                     (progn
                       (ok (loop repeat 1200
                                 thereis (search "serverInfo" (ignore-errors (raw-http-post port (legacy-initialize 1))))
                                 do (sleep 0.1))
                           "the child serves over http")
                       (process-protocol:run (list "kill" "-INT" (princ-to-string (process-protocol:pid p))))
                       (ok (loop repeat 200
                                 unless (process-protocol:alive-p p) return t
                                 do (sleep 0.1))
                           (format nil "the child exits on SIGINT; log:~%~A" (log-tail log))))
                  (when (process-protocol:alive-p p)
                    (process-protocol:kill p :force t)))))))))

(deftest exception-ports-reset
  ;; #27: MAIN clears inherited Mach exception ports (SBCL on macOS only)
  (ok (eq #+(and sbcl darwin) t #-(and sbcl darwin) nil
          (process-protocol:reset-inherited-exception-ports)))
  (ok (equal (list (+ 1 2)) '(3)) "the image still runs after the reset"))
