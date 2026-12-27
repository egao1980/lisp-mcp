(in-package #:lisp-mcp/tests)

;;; #82, #83: what took the servers down or hid their tools while several
;;; lanes shared them.

;;; #83 (and the lisp-image "drops" of #82): Claude Code reports tools that
;;; leave the list as gone ("mcp__lisp-image__* no longer available") and
;;; does not hand tools added by list_changed to running subagents. So the
;;; stdio server lists every tool by default, and a tool no connection can
;;; run answers with a tool error.
(deftest server-lists-every-tool-by-default
  (with-project (root)
    (let ((command (server-child-command root))
          (log (merge-pathnames "server-stderr.log" root)))
      (if (null command)
          (skip "this Lisp cannot start itself (current-lisp-command)")
          (let ((client (mcp:mcp-connect :backend (mcp-backend-stdio:make-stdio-mcp-backend)
                                         :command command :directory root :error-output log
                                         :era :legacy :name "lisp-mcp-test")))
            (unwind-protect
                 (progn
                   (mcp:mcp-initialize client)
                   (let ((names (mapcar #'mcp:mcp-tool-name (mcp:list-tools client :timeout 120))))
                     (ok (member "repl-eval" names :test #'string=) "repl-eval listed with no connection")
                     (ok (member "repl-run-tests" names :test #'string=) "repl-run-tests listed"))
                   (multiple-value-bind (text error) (funcall (client-caller client) "repl-eval" "code" "1")
                     (ok error "repl-eval with no connection is a tool error")
                     (ok (search "No live image" text) text)))
              (mcp-backend-stdio:close-stdio-mcp-client client :timeout 10)))))))

(deftest live-tool-list-is-still-there
  (ok (eq :all (lisp-mcp::parse-tool-list "all")))
  (ok (eq :live (lisp-mcp::parse-tool-list "live"))))

;;; #82: a tool that exhausts the control stack (deeply nested code) ends the
;;; call with a tool error; it does not reach the thread's top level, which
;;; ends the server.
(defun deep-code (depth)
  (concatenate 'string (make-string depth :initial-element #\() (make-string depth :initial-element #\))))

(deftest stack-exhaustion-is-a-tool-error
  (with-project (root)
    (multiple-value-bind (text error)
        (edit "path" "deep.lisp" "op" "new-file" "code" (deep-code 300000) "dry_run" t)
      (ok error "a tool error")
      (ok (search "exhausted" text) text))
    (ok (search "No connections" (call "repl-list")) "the server goes on")))

(deftest stack-exhaustion-over-stdio
  (with-project (root)
    (let ((command (server-child-command root))
          (log (merge-pathnames "server-stderr.log" root)))
      (if (null command)
          (skip "this Lisp cannot start itself (current-lisp-command)")
          (let ((client (mcp:mcp-connect :backend (mcp-backend-stdio:make-stdio-mcp-backend)
                                         :command command :directory root :error-output log
                                         :era :legacy :name "lisp-mcp-test")))
            (unwind-protect
                 (let ((caller (client-caller client)))
                   (mcp:mcp-initialize client)
                   (multiple-value-bind (text error)
                       (funcall caller "edit" "dry_run" t
                                "edits" (vector (mcp:json-object "op" "new-file" "path" "deep.lisp"
                                                                 "code" (deep-code 300000))))
                     (ok error "a tool error")
                     (ok (search "exhausted" text) text))
                   (ok (search "No connections" (funcall caller "repl-list")) "the server goes on"))
              (mcp-backend-stdio:close-stdio-mcp-client client :timeout 10)))))))

;;; #82: lisp-code ran out of heap. Every edit and pattern locator read every
;;; .lisp under the root (a workspace of 7000 files, 1.7 GB parsed), and the
;;; parsed-source cache kept them all, deleted files included.

(defun cache-keys ()
  (loop for k being the hash-keys of (lisp-mcp::cache-entries (lisp-mcp::state-cache lisp-mcp::*state*))
        collect (lisp-mcp::relative-name k)))

(defun repo-file (root repo name text &key (git :directory))
  "Write REPO/NAME under ROOT; REPO gets a .git directory (or a .git file, as a worktree)."
  (ecase git
    (:directory (ensure-directories-exist (merge-pathnames (format nil "~A/.git/" repo) root)))
    (:file (write-project-file root (format nil "~A/.git" repo) "gitdir: elsewhere")))
  (write-project-file root (format nil "~A/~A" repo name) text))

(deftest edit-reads-its-own-repository
  (with-project (root)
    (repo-file root "a" "x.lisp" (format nil "(defun f (x)~%  x)~%"))
    (repo-file root "a" "src/y.lisp" (format nil "(defun g () 1)~%"))
    (repo-file root "b" "z.lisp" (format nil "(defun h () 2)~%") :git :file)
    (write-project-file root "top.lisp" (format nil "(defun top () 3)~%"))
    (flet ((read-by (function)
             (let ((lisp-mcp::*files-read* (list '())))
               (multiple-value-bind (text error) (funcall function)
                 (ok (not error) text))
               (sort (remove-duplicates (mapcar #'file-namestring (first lisp-mcp::*files-read*)) :test #'string=)
                     #'string<))))
      (ok (equal '("x.lisp" "y.lisp")
                 (read-by (lambda () (edit "path" "a/x.lisp" "op" "replace" "locator" "(defun f ___)"
                                           "code" "(defun f (x) (1+ x))"))))
          "an edit reads repository a only")
      (ok (equal '("z.lisp") (read-by (lambda () (call "source-check" "path" "b/z.lisp"))))
          "source-check reads repository b only"))))

(deftest edit-in-a-plain-root-reads-the-root
  (with-project (root)
    (write-project-file root "x.lisp" (format nil "(defun f (x)~%  x)~%"))
    (write-project-file root "sub/y.lisp" (format nil "(defun g () 1)~%"))
    (let ((lisp-mcp::*files-read* (list '())))
      (multiple-value-bind (text error)
          (edit "path" "x.lisp" "op" "replace" "locator" "(defun f ___)" "code" "(defun f (x) (1+ x))")
        (ok (not error) text))
      (ok (member "y.lisp" (first lisp-mcp::*files-read*) :key #'file-namestring :test #'string=)
          "the whole root was read"))))

(deftest source-cache-is-bounded
  (with-project (root)
    (dotimes (i 30)
      (write-project-file root (format nil "f~2,'0D.lisp" i)
                          (format nil "(defun f~D ()~%  ~S)~%" i (make-string 200 :initial-element #\a))))
    (let ((lisp-mcp::*source-cache-limit* 2000))
      (ok (= 30 (length (lisp-mcp::project-sources))) "the call still gets every file")
      (let ((cache (lisp-mcp::state-cache lisp-mcp::*state*)))
        (ok (<= (lisp-mcp::cache-bytes cache) 2000) (format nil "~D bytes kept" (lisp-mcp::cache-bytes cache)))
        (ok (< 0 (hash-table-count (lisp-mcp::cache-entries cache)) 30))
        (ok (member "f29.lisp" (cache-keys) :test #'string=) "the newest stay")))))

(deftest deleted-files-leave-the-cache
  (with-project (root)
    (write-project-file root "keep.lisp" (format nil "(defun keep () 1)~%"))
    (let ((gone (write-project-file root "wt/gone.lisp" (format nil "(defun gone () 2)~%"))))
      (lisp-mcp::project-sources)
      (ok (member "wt/gone.lisp" (cache-keys) :test #'string=))
      (uiop:delete-directory-tree (uiop:pathname-directory-pathname gone) :validate t)
      (lisp-mcp::project-sources)
      (ok (equal '("keep.lisp") (cache-keys)) "a deleted directory's files are dropped")
      (ok (= (length "(defun keep () 1)
") (lisp-mcp::cache-bytes (lisp-mcp::state-cache lisp-mcp::*state*)))))))
