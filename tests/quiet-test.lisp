(in-package #:lisp-mcp/tests)

;;; #117: a client that never sent logging/setLevel gets responses and nothing
;;; else it did not ask for, and the server writes nothing to its stderr (the
;;; client prints a stdio server's stderr in its console). Driven as a client
;;; sees it: MAIN in a child Lisp over stdio, every notification recorded.

(defparameter *quiet-notifications* '("notifications/tools/list_changed")
  "Notifications a client gets without asking for log messages: the tool list
changed. resources/updated comes only for a subscribed URI (none here).")

(defun file-length-of (path)
  (if (probe-file path)
      (with-open-file (in path :element-type '(unsigned-byte 8)) (file-length in))
      0))

(defun file-text-from (path start)
  "PATH's text from octet START on."
  (if (probe-file path)
      (with-open-file (in path :element-type '(unsigned-byte 8))
        (file-position in start)
        (let ((octets (make-array (- (file-length in) start) :element-type '(unsigned-byte 8))))
          (read-sequence octets in)
          (babel:octets-to-string octets :encoding :utf-8 :errorp nil)))
      ""))

(defun drive-noisy-events (caller root)
  "Through CALLER, everything that used to talk on its own: a spawn, image
output while idle, a compile with warnings, a job that outlives its timeout,
a job that ends in an error, another runtime's backend loaded, a disconnect."
  (write-project-file root "warn.lisp"
                      (format nil "(defun quiet-w () (quiet-undefined-fn) (let ((unused 1)) 2))~%"))
  (funcall caller "repl-spawn" "backend" "slynk" "name" "quiet")
  (funcall caller "repl-eval" "connection" "quiet"
           "code" "(progn (sb-thread:make-thread (lambda () (sleep 0.5) (format t \"idle-output~%\") (finish-output) (format *error-output* \"idle-error~%\") (finish-output *error-output*))) :started)")
  (funcall caller "repl-compile" "connection" "quiet" "path" "warn.lisp")
  (let ((job (job-id-in (funcall caller "repl-eval" "connection" "quiet"
                                 "code" "(progn (sleep 3) :slept)" "timeout" 1))))
    (sleep 4)
    (funcall caller "job-wait" "id" job "timeout" 30))
  (let ((job (job-id-in (funcall caller "repl-eval" "connection" "quiet"
                                 "code" "(progn (sleep 2) (error \"quiet-job-boom\"))" "timeout" 1))))
    (sleep 3)
    (funcall caller "job-wait" "id" job "timeout" 30)
    (funcall caller "debug-invoke-restart" "connection" "quiet" "restart" 0))
  (unless (runtime-missing "repl-backend-shell" "bash")
    (funcall caller "repl-spawn" "backend" "shell" "name" "quiet-sh")
    (funcall caller "repl-disconnect" "connection" "quiet-sh"))
  ;; an image that exits on its own: its connection dies
  (funcall caller "repl-spawn" "backend" "slynk" "name" "quiet-dies")
  (ignore-errors (funcall caller "repl-eval" "connection" "quiet-dies" "code" "(sb-ext:exit :abort t)" "timeout" 5))
  (sleep 2)
  (funcall caller "repl-disconnect" "connection" "quiet-dies")
  (funcall caller "repl-disconnect" "connection" "quiet")
  (sleep 1))

(deftest nothing-unasked-reaches-a-stdio-client
  (with-project (root)
    (let ((command (server-child-command root))
          (log (merge-pathnames "server-stderr.log" root))
          (sent '())
          (lock (bt2:make-lock)))
      (if (null command)
          (skip "this Lisp cannot start itself (current-lisp-command)")
          (let ((client (mcp:mcp-connect :backend (mcp-backend-stdio:make-stdio-mcp-backend)
                                         :command command :directory root :error-output log
                                         :era :legacy :name "lisp-mcp-test"
                                         :notification-hook (lambda (client method params)
                                                              (declare (ignore client))
                                                              (bt2:with-lock-held (lock)
                                                                (push (cons method params) sent)))))
                (start 0))
            (unwind-protect
                 (progn
                   (mcp:mcp-initialize client)
                   ;; what the test's child setup loads goes to stderr before MAIN
                   (setf start (file-length-of log))
                   (drive-noisy-events (client-caller client) root)
                   (let ((unasked (remove-if (lambda (n) (member (car n) *quiet-notifications* :test #'string=))
                                             (bt2:with-lock-held (lock) (reverse sent))))
                         (stderr (file-text-from log start)))
                     (ok (null unasked)
                         (format nil "no unasked notifications; got ~{~A~^, ~}"
                                 (mapcar (lambda (n) (format nil "~A ~A" (car n)
                                                             (let ((p (cdr n)))
                                                               (and (hash-table-p p) (gethash "data" p)))))
                                         unasked)))
                     (ok (string= "" (string-trim '(#\Space #\Newline #\Return #\Tab) stderr))
                         (format nil "nothing on the server's stderr; got:~%~A" stderr))))
              (mcp-backend-stdio:close-stdio-mcp-client client :timeout 10)))))))
