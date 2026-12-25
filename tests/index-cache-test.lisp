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

(deftest index-cache-warm-start
  ;; #93: a server started on a written cache reads only the files that matter
  (with-project (root)
    (index-project root)
    (let ((cache (index-cache-dir root)))
      (multiple-value-bind (text read) (cold-find root cache)
        (ok (search "repo/src/target.lisp:3:0 defun TARGET" text) text)
        (ok (> (length read) 20) "the first server reads the project"))
      (ok (= 1 (length (cache-files cache))) "one cache file for the root, written before the tool returns")
      (multiple-value-bind (text read) (cold-find root cache)
        (ok (search "repo/src/target.lisp:3:0 defun TARGET" text) text)
        (ok (subsetp read '("target.lisp") :test #'string=) (format nil "read ~{~A~^ ~}" read))))))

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
  ;; #93: a cache file of another lisp-mcp version, or one that does not read,
  ;; is dropped: no error, the project is read, and a good file is written
  (dolist (text (list (format nil "(:lisp-mcp-index :version \"0.0.0\")~%") "(:lisp-mcp-index :version ((("))
    (with-project (root)
      (index-project root)
      (let ((cache (index-cache-dir root)))
        (cold-find root cache)
        (let ((file (first (cache-files cache))))
          (with-open-file (out file :direction :output :if-exists :supersede)
            (write-string text out))
          (multiple-value-bind (found read) (cold-find root cache)
            (ok (search "repo/src/target.lisp:3:0 defun TARGET" found) found)
            (ok (> (length read) 20) (format nil "~S is not trusted" text)))
          (let ((header (with-open-file (in (first (cache-files cache)))
                          (with-standard-io-syntax (let ((*read-eval* nil)) (read in nil))))))
            (ok (and (consp header) (eq (first header) :lisp-mcp-index)
                     (equal (getf (rest header) :version)
                            (asdf:component-version (asdf:find-system "lisp-mcp"))))
                (format nil "rewritten: ~S" header))))))))

(deftest index-cache-command-line
  ;; #93: --index-cache DIR, else LISP_MCP_INDEX_CACHE
  (ok (equal (getf (parse-with '("--index-cache" "/c")) :index-cache) "/c"))
  (ok (equal (getf (parse-with '() "LISP_MCP_INDEX_CACHE" "/env") :index-cache) "/env"))
  (ok (null (getf (parse-with '()) :index-cache)) "off by default")
  (ok (search "--index-cache" (with-output-to-string (*standard-output*)
                                 (lisp-mcp:main :args '("--help"))))))
