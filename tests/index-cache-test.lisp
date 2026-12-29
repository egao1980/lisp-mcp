(in-package #:lisp-mcp/tests)

;;; #93: the code index kept on disk, so a restart does not read every file
;;; again. MAKE-LISP-MCP-SERVER :INDEX-CACHE DIR (or --index-cache DIR,
;;; LISP_MCP_INDEX_CACHE) keeps one file per root in DIR; default off.

(defun index-cache-dir (root)
  "A cache directory under ROOT that the index does not list (hidden)."
  (merge-pathnames ".lisp-mcp-index/" root))

(defun cache-files (cache)
  (and (probe-file cache) (uiop:directory-files cache)))

(defun cold-find (root cache)
  "Find idx:target with a new server on ROOT (a restart) and the index cache
CACHE (NIL: none) → (values text files-read)."
  (let ((*server* (lisp-mcp:make-lisp-mcp-server :root root :index-cache cache))
        (lisp-mcp::*source-cache-limit* 1))
    (watched (lambda () (call "source-find-definitions" "symbol" "idx:target")))))

(defun cache-rows (cache sql &rest params)
  "The rows SQL gives on CACHE's one database, each a list of values."
  (stack-sql:with-connection (db :driver :sqlite3 :database-name (first (cache-files cache)))
    (loop for row in (stack-sql:fetch-all (stack-sql:execute db sql params))
          collect (loop for (nil value) on row by #'cddr collect value))))

(deftest index-cache-warm-start
  ;; #93: a server started on a written cache reads only the files that matter
  (with-project (root)
    (index-project root)
    (let ((cache (index-cache-dir root)))
      (multiple-value-bind (text read) (cold-find root cache)
        (ok (search "repo/src/target.lisp:3:0 defun TARGET" text) text)
        (ok (> (length read) 20) "the first server reads the project"))
      (ok (= 1 (length (cache-files cache))) "one database for the root, written and closed")
      (ok (equal (pathname-type (first (cache-files cache))) "sqlite"))
      (multiple-value-bind (text read) (cold-find root cache)
        (ok (search "repo/src/target.lisp:3:0 defun TARGET" text) text)
        (ok (subsetp read '("target.lisp") :test #'string=) (format nil "read ~{~A~^ ~}" read))))))

(deftest index-cache-packages-after-a-restart
  ;; #225: a row holds the text of the package forms; their names and places are
  ;; read from it, not from the files
  (with-project (root)
    (index-project root)
    (let ((cache (index-cache-dir root)) (first nil))
      (flet ((packages ()
               (let ((*server* (lisp-mcp:make-lisp-mcp-server :root root :index-cache cache)))
                 (watched (lambda () (call "source-packages"))))))
        (setf first (packages))
        (ok (search "IDX  repo/package.lisp:1:0" first) first)
        (multiple-value-bind (text read) (packages)
          (ok (equal first text))
          (ok (null read) (format nil "read ~{~A~^ ~}" read)))))))

(deftest index-cache-reads-changed-files-again
  ;; #93: an entry whose date or size changed since the cache was written is not trusted
  (with-project (root)
    (index-project root)
    (let ((cache (index-cache-dir root)))
      (cold-find root cache)
      (write-changed-file root "repo/src/f2.lisp"
                          (format nil "(in-package #:idx)~%~%(defmethod target ((x string)) x)~%"))
      (multiple-value-bind (text read) (cold-find root cache)
        (ok (search "repo/src/f2.lisp" text) text)
        (ok (member "f2.lisp" read :test #'string=) "the changed file is read")
        (ok (subsetp read '("target.lisp" "f2.lisp") :test #'string=) (format nil "read ~{~A~^ ~}" read))))))

(deftest index-cache-off-by-default
  ;; #93: no :index-cache, no file: each server reads the project
  (with-project (root)
    (index-project root)
    (cold-find root nil)
    (multiple-value-bind (text read) (cold-find root nil)
      (ok (search "repo/src/target.lisp:3:0 defun TARGET" text) text)
      (ok (> (length read) 20) "without a cache a restart reads the project"))))

(deftest index-cache-ignores-a-stale-or-broken-file
  ;; #93, #217: rows of another lisp-mcp version, a row that makes no sense and
  ;; a file that is no database are dropped: no error, the project is read, and
  ;; good rows are written
  (flet ((damage (cache how)
           (ecase how
             (:version (cache-rows cache "UPDATE file SET stamp = 'lisp-mcp 0.0.0'"))
             (:row (cache-rows cache "UPDATE file SET symbols = 'x', date = 'y'"))
             (:schema (cache-rows cache "PRAGMA user_version = 99"))
             (:garbage (with-open-file (out (first (cache-files cache)) :direction :output :if-exists :supersede)
                         (dotimes (i 2000) (write-string "not a database " out)))))))
    (dolist (how '(:version :row :schema :garbage))
      (with-project (root)
        (index-project root)
        (let ((cache (index-cache-dir root)))
          (cold-find root cache)
          (damage cache how)
          (multiple-value-bind (found read) (cold-find root cache)
            (ok (search "repo/src/target.lisp:3:0 defun TARGET" found) found)
            (ok (> (length read) 20) (format nil "~A is not trusted" how)))
          (multiple-value-bind (found read) (cold-find root cache)
            (ok (search "repo/src/target.lisp:3:0 defun TARGET" found) found)
            (ok (subsetp read '("target.lisp") :test #'string=) (format nil "~A: written again" how))))))))

(deftest index-cache-writes-only-what-changed
  ;; #217: a changed file replaces its own row, a deleted one loses its row
  (with-project (root)
    (index-project root)
    (let ((cache (index-cache-dir root)))
      (cold-find root cache)
      (let ((count (caar (cache-rows cache "SELECT count(*) FROM file"))))
        (cache-rows cache "UPDATE file SET checked = checked + 7")
        (write-changed-file root "repo/src/target.lisp" (format nil "(in-package #:idx)~2%(defun target () 2)~%"))
        (cold-find root cache)
        (ok (equal (cache-rows cache "SELECT count(*) FROM file") (list (list count))))
        (ok (equal (cache-rows cache "SELECT name FROM file WHERE checked <= (SELECT max(checked) FROM file) - 6")
                   '(("repo/src/target.lisp")))
            "the other rows were not written again")
        (delete-file (merge-pathnames "repo/src/target.lisp" root))
        (cold-find root cache)
        (ok (equal (cache-rows cache "SELECT count(*) FROM file") (list (list (1- count)))))
        (ok (null (cache-rows cache "SELECT name FROM file WHERE name = 'repo/src/target.lisp'")))))))

(deftest index-cache-gives-back-what-memory-dropped
  ;; #217: past the memory limit a summary comes from its row; its file is not read
  (with-project (root)
    (index-project root :files 60)
    (let ((cache (index-cache-dir root)))
      (cold-find root cache)
      (let ((lisp-mcp::*code-index-limit* 6000))
        (multiple-value-bind (text read) (cold-find root cache)
          (ok (search "repo/src/target.lisp:3:0 defun TARGET" text) text)
          (ok (subsetp read '("target.lisp") :test #'string=) (format nil "read ~{~A~^ ~}" read)))))))

(deftest index-cache-keeps-a-part-of-a-stopped-build
  ;; #217: the index thread saves as it goes, so a restart goes on from there
  (with-project (root)
    (index-project root :files 60)
    (let ((cache (index-cache-dir root))
          (batch lisp-mcp::*index-save-batch*)
          (real (fdefinition 'lisp-mcp::summarize-source))
          (saved 0)
          (reads 0))
      (unwind-protect
           (progn
             ;; global: the index thread sees them
             (setf lisp-mcp::*index-save-batch* 10
                   (fdefinition 'lisp-mcp::summarize-source)
                   (lambda (&rest args)
                     (when (= (incf reads) 36)
                       (setf saved (caar (cache-rows cache "SELECT count(*) FROM file")))
                       (error 'storage-condition))
                     (apply real args)))
             (cold-find root cache))
        (setf lisp-mcp::*index-save-batch* batch
              (fdefinition 'lisp-mcp::summarize-source) real))
      (ok (<= 20 saved 35) (format nil "~D rows written while the index was built" saved))
      (multiple-value-bind (text read) (cold-find root cache)
        (ok (search "repo/src/target.lisp:3:0 defun TARGET" text) text)
        (ok (< (length read) 40) (format nil "~D files read" (length read)))))))

(deftest index-cache-command-line
  ;; #93: --index-cache DIR, else LISP_MCP_INDEX_CACHE
  (ok (equal (getf (parse-with '("--index-cache" "/c")) :index-cache) "/c"))
  (ok (equal (getf (parse-with '() "LISP_MCP_INDEX_CACHE" "/env") :index-cache) "/env"))
  (ok (null (getf (parse-with '()) :index-cache)) "off by default")
  (ok (search "--index-cache" (with-output-to-string (*standard-output*)
                                (lisp-mcp:main :args '("--help"))))))
