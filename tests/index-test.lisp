(in-package #:lisp-mcp/tests)

;;; #91: the code index. A file is read again only when it changed; tools
;;; read only the files that can matter.

(defun backdate-tree (root)
  "Set ROOT and every file and directory under it an hour back where the
platform can (not Windows): the index looks again at anything written in
the last seconds."
  (let ((old (- (get-universal-time) 3600)))
    (labels ((walk (dir)
               (dolist (f (uiop:directory-files dir)) (cl-stack-pathlib:set-mtime f old))
               (dolist (d (uiop:subdirectories dir))
                 (walk d)
                 (cl-stack-pathlib:set-mtime d old))))
      (walk root)
      (cl-stack-pathlib:set-mtime root old))))

(defun write-changed-file (root name text)
  "Write NAME as a change half an hour ago: changed, and old enough to trust."
  (cl-stack-pathlib:set-mtime (write-project-file root name text) (- (get-universal-time) 1800)))

(defun watched (function &key (trust-dates t))
  "→ (values FUNCTION's first value, names of the files it read, namestrings
of the directories it listed). With TRUST-DATES every date is trusted
(*RACY-WINDOW*), as Windows cannot backdate files."
  (progv '(lisp-mcp::*files-read* lisp-mcp::*directories-listed* lisp-mcp::*racy-window*)
      (list () () (if trust-dates -1000000 lisp-mcp::*racy-window*))
    (let ((value (funcall function)))
      (values value
              (remove-duplicates (mapcar #'file-namestring (symbol-value 'lisp-mcp::*files-read*))
                                 :test #'string=)
              (symbol-value 'lisp-mcp::*directories-listed*)))))

(defun index-project (root &key (files 20))
  "A repository under ROOT: a package, a macro file, FILES plain files and
src/target.lisp, all an hour old."
  (write-project-file root "repo/.git" "gitdir: elsewhere")
  (write-project-file root "repo/package.lisp"
                      "(defpackage #:idx (:use #:cl) (:export #:with-thing #:target))")
  (write-project-file root "repo/macros.lisp"
                      (format nil "(in-package #:idx)~%~%(defmacro with-thing ((var) &body body) `(let ((,var 1)) ,@body))~%"))
  (dotimes (i files)
    (write-project-file root (format nil "repo/src/f~D.lisp" i)
                        (format nil "(in-package #:idx)~%~%(defun f~D ()~%  ~D)~%" i i)))
  (write-project-file root "repo/src/target.lisp" (format nil "(in-package #:idx)~%~%(defun target () :here)~%"))
  (backdate-tree root))

(deftest index-edit-reads-only-changed-files
  ;; #91: an edit after a one-file change reads that file, not the repository,
  ;; and learns indentation again only when a macro changed
  (with-project (root)
    (index-project root)
    (let ((lisp-mcp::*source-cache-limit* 1))
      (multiple-value-bind (text read)
          (watched (lambda () (edit "op" "replace" "path" "repo/src/f1.lisp" "locator" "defun f1" "code" "(defun f1 () 1)")))
        (ok (search "Wrote repo/src/f1.lisp" text) text)
        (ok (> (length read) 20) "the first edit reads the repository"))
      (write-changed-file root "repo/src/f2.lisp" (format nil "(in-package #:idx)~%~%(defun f2 ()~%  :changed)~%"))
      (multiple-value-bind (text read)
          (watched (lambda () (edit "op" "replace" "path" "repo/src/f1.lisp" "locator" "defun f1"
                                    "code" (format nil "(defun f1 ()~%(with-thing (x)~%x))"))))
        (ok (search "Wrote repo/src/f1.lisp" text) text)
        (ok (subsetp read '("f1.lisp" "f2.lisp") :test #'string=) (format nil "read ~{~A~^ ~}" read))
        (ok (search (format nil "(with-thing (x)~%    x)") (project-text root "repo/src/f1.lisp"))
            "the macro is still known"))
      ;; a new macro: the macro file is read again, and only it
      (write-changed-file root "repo/macros.lisp"
                          (format nil "(in-package #:idx)~%~%(defmacro with-thing ((var) &body body) `(let ((,var 1)) ,@body))~%~%(defmacro with-other (a b &body body) (list a b body))~%"))
      (multiple-value-bind (text read)
          (watched (lambda () (edit "op" "replace" "path" "repo/src/f1.lisp" "locator" "defun f1"
                                    "code" (format nil "(defun f1 ()~%(with-other 1 2~%x))"))))
        (ok (search "Wrote repo/src/f1.lisp" text) text)
        (ok (subsetp read '("f1.lisp" "macros.lisp") :test #'string=) (format nil "read ~{~A~^ ~}" read))
        (ok (search (format nil "(with-other 1 2~%    x)") (project-text root "repo/src/f1.lisp"))
            "the new macro indents")))))

(deftest index-find-definitions-warm
  ;; #91: a warm index answers from the files that name the symbol
  (with-project (root)
    (index-project root)
    (let ((lisp-mcp::*source-cache-limit* 1))
      (multiple-value-bind (text read) (watched (lambda () (call "source-find-definitions" "symbol" "idx:target")))
        (ok (search "repo/src/target.lisp:3:0 defun TARGET" text) text)
        (ok (> (length read) 20) "the first call reads the project"))
      (multiple-value-bind (text read dirs) (watched (lambda () (call "source-find-definitions" "symbol" "idx:target")))
        (ok (search "repo/src/target.lisp:3:0 defun TARGET" text) text)
        (ok (subsetp read '("target.lisp") :test #'string=) (format nil "read ~{~A~^ ~}" read))
        (if (uiop:os-windows-p)
            (skip "Windows gives directories no write date: each is listed again")
            (ok (null dirs) (format nil "listed ~{~A~^ ~}" dirs))))
      (multiple-value-bind (text read) (watched (lambda () (call "source-find-references" "symbol" "idx:target")))
        (ok (search "repo/package.lisp" text) text)
        (ok (search "repo/src/target.lisp" text) text)
        (ok (subsetp read '("target.lisp") :test #'string=) (format nil "read ~{~A~^ ~}" read)))
      ;; a new file in a new directory is found; only it and the definition are read
      (write-project-file root "repo/src/more/extra.lisp"
                          (format nil "(in-package #:idx)~%(defun target-2 () 2)~%(defmethod target ((x integer)) x)~%"))
      (multiple-value-bind (text read)
          ;; a directory written in this second keeps its date: look again
          (watched (lambda () (call "source-find-definitions" "symbol" "idx:target"))
                   :trust-dates nil)
        (ok (search "repo/src/more/extra.lisp" text) text)
        (if (uiop:os-windows-p)
            (skip "Windows cannot backdate: files written in this second are read again")
            (ok (subsetp read '("target.lisp" "extra.lisp") :test #'string=)
                (format nil "read ~{~A~^ ~}" read)))))))

(deftest index-packages-warm
  ;; #91: source-packages answers from the package forms the index keeps
  (with-project (root)
    (index-project root)
    (let ((lisp-mcp::*source-cache-limit* 1))
      (multiple-value-bind (text read) (watched (lambda () (call "source-packages")))
        (ok (search "IDX  repo/package.lisp:1:0" text) text)
        (ok (> (length read) 20) "the first call reads the project"))
      (multiple-value-bind (text read) (watched (lambda () (call "source-packages")))
        (ok (search "IDX  repo/package.lisp:1:0" text) text)
        (ok (search "2 exports" text) text)
        (ok (null read) (format nil "read ~{~A~^ ~}" read))))))

(deftest index-memory-stays-within-limit
  ;; #91: with many projects under the root, the index drops the least recently used
  (with-project (root)
    (let ((lisp-mcp::*code-index-limit* (* 64 1024))
          (lisp-mcp::*source-cache-limit* (* 8 1024)))
      (dotimes (p 12)
        (write-project-file root (format nil "p~D/.git" p) "gitdir: elsewhere")
        (dotimes (i 15)
          (write-project-file root (format nil "p~D/f~D.lisp" p i)
                              (format nil "(defpackage #:p~D-~D (:use #:cl) (:export #:a #:b))~%(in-package #:p~D-~D)~%(defun g~D () '(~{s~D~^ ~}))~%"
                                      p i p i i (alexandria:iota 40)))))
      (backdate-tree root)
      (dotimes (p 12)
        (multiple-value-bind (text error)
            (edit "op" "replace" "path" (format nil "p~D/f0.lisp" p) "locator" "defun g0" "code" "(defun g0 () 0)")
          (ok (not error) text)))
      (let ((index (lisp-mcp::state-index lisp-mcp:*state*)))
        (ok (<= (lisp-mcp::index-bytes index) lisp-mcp::*code-index-limit*)
            (format nil "index ~D bytes" (lisp-mcp::index-bytes index)))
        (ok (< (hash-table-count (lisp-mcp::index-files index)) 180) "some files were dropped"))
      ;; dropped files are read again when asked for
      (ok (search "p3/f7.lisp" (call "source-find-definitions" "symbol" "g7" "package" "p3-7")))
      (ok (<= (lisp-mcp::index-bytes (lisp-mcp::state-index lisp-mcp:*state*)) lisp-mcp::*code-index-limit*)))))
