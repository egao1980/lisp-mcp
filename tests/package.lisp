(defpackage #:lisp-mcp/tests
  (:use #:cl #:rove)
  (:local-nicknames (#:mcp #:mcp-protocol)))

;;; rpc-protocol and sse-protocol come with lisp-mcp/http; the tests use them by name.

(in-package #:lisp-mcp/tests)

(defvar *server* nil)

(defun call (tool &rest kvs)
  "Call TOOL; → (values text error-p)."
  (let* ((result (mcp:call-tool *server* tool (apply #'mcp:json-object kvs)))
         (content (gethash "content" result)))
    (values (format nil "~{~A~}" (map 'list (lambda (c) (gethash "text" c)) content))
            (gethash "isError" result))))

(defparameter *call-keys* '("dry_run" "compile" "connection" "verbose")
  "Arguments of the edit call itself; the rest go in its one item.")

(defun edit-args (kvs)
  "The edit tool's arguments for one operation: KVS mixes the item's fields
and the call's (*CALL-KEYS*)."
  (let ((call '()) (item '()))
    (loop for (k v) on kvs by #'cddr
          do (if (member k *call-keys* :test #'string=)
                 (setf call (list* k v call))
                 (setf item (list* k v item))))
    (list* "edits" (vector (apply #'mcp:json-object item)) call)))

(defun edit (&rest kvs)
  "Call edit with one operation (see EDIT-ARGS). → (values text error-p)."
  (apply #'call "edit" (edit-args kvs)))

(defun edits (path &rest items)
  "Call edit on PATH with ITEMS (plists); a plist's leading keyword pairs
:dry-run / :compile / :verbose set the call's. → (values text error-p)."
  (let ((call-args (loop while (keywordp (first items))
                         nconc (list (string-downcase (substitute #\_ #\- (string (pop items)))) (pop items)))))
    (apply #'call "edit" "path" path
           "edits" (map 'vector (lambda (kvs) (apply #'mcp:json-object kvs)) items)
           call-args)))

(defun write-project-file (root name text)
  (let ((path (merge-pathnames name root)))
    (ensure-directories-exist path)
    (alexandria:write-string-into-file text path :if-exists :supersede)
    path))

(defun delete-project-root (root)
  "Delete ROOT. Windows: a just-closed image can hold it a moment, so retry."
  (loop for attempt from 1
        do (handler-case
               (return (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
             (file-error (e)
               (when (>= attempt 40) (error e))
               (sleep 0.25)))))

(rove-fixtures:deffixture project-root ()
  "A fresh directory under the temporary directory, deleted afterwards (#141)."
  (let ((root (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "lisp-mcp-test-~D/" (random 1000000 (make-random-state t)))
                                (uiop:temporary-directory)))))
    (ensure-directories-exist root)
    (rove-fixtures:yield root)
    (delete-project-root root)))

(defmacro with-project ((root) &body body)
  "Run BODY with ROOT a fresh project directory and *SERVER* a server rooted there."
  `(rove-fixtures:with-fixture (,root project-root)
     (let ((*server* (lisp-mcp:make-lisp-mcp-server :root ,root)))
       ,@body)))
