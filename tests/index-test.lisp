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
  (let ((read (list '())) (listed (list '())))
    (progv '(lisp-mcp::*files-read* lisp-mcp::*directories-listed* lisp-mcp::*racy-window*)
        (list read listed (if trust-dates -1000000 lisp-mcp::*racy-window*))
      (let ((value (funcall function)))
        (values value
                (remove-duplicates (mapcar #'file-namestring (first read)) :test #'string=)
                (first listed))))))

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

;;; #213: one-file calls do not wait for the index

(defun seconds-of (function)
  "→ (values FUNCTION's first value, the seconds it took)."
  (let* ((start (get-internal-real-time))
         (value (funcall function)))
    (values value (/ (- (get-internal-real-time) start) internal-time-units-per-second 1.0))))

(defun call-with-held-index (function)
  "Call FUNCTION while reading any file for the index takes until it returns:
the build a call starts gets nowhere."
  (let* ((real (fdefinition 'lisp-mcp::summarize-source))
         (held t)
         (deadline (+ (get-universal-time) 60)))
    (unwind-protect
         (progn
           (setf (fdefinition 'lisp-mcp::summarize-source)
                 (lambda (&rest args)
                   (loop while (and held (< (get-universal-time) deadline)) do (sleep 0.01))
                   (apply real args)))
           (funcall function))
      (setf held nil)
      (lisp-mcp::wait-for-index-builds lisp-mcp::*state*)
      (setf (fdefinition 'lisp-mcp::summarize-source) real))))

(deftest one-file-calls-do-not-wait-for-the-index
  (with-project (root)
    (index-project root :files 5)
    (call-with-held-index
     (lambda ()
       (flet ((quick (what wanted function)
                (multiple-value-bind (text seconds) (seconds-of function)
                  (ok (search wanted text) (format nil "~A: ~A" what text))
                  (ok (< seconds 1) (format nil "~A took ~,2F s" what seconds)))))
         (quick "outline" "target" (lambda () (call "source-outline" "path" "repo/src/target.lisp")))
         (quick "read" ":here" (lambda () (call "source-read" "path" "repo/src/target.lisp" "locator" "defun target")))
         (quick "edit" "Wrote repo/src/f1.lisp"
                (lambda () (edit "op" "replace" "path" "repo/src/f1.lisp" "locator" "defun f1" "code" "(defun f1 () 1)")))
         (quick "edit says what it does not know" "index"
                (lambda () (edit "op" "replace" "path" "repo/src/f2.lisp" "locator" "defun f2" "code" "(defun f2 () 2)"))))))
    (ok (search "(with-thing (x)
    x)"
                (progn (edit "op" "replace" "path" "repo/src/f1.lisp" "locator" "defun f1"
                             "code" (format nil "(defun f1 ()~%(with-thing (x)~%x))"))
                  (project-text root "repo/src/f1.lisp")))
        "with the index built, the macro is known")))

(deftest a-search-says-how-far-the-index-is
  (with-project (root)
    (index-project root :files 5)
    (call-with-held-index
     (lambda ()
       (let ((lisp-mcp::*search-seconds* 1))
         (multiple-value-bind (text seconds)
             (seconds-of (lambda () (call "source-find-definitions" "symbol" "idx:target")))
           (ok (search "PARTIAL" text) text)
           (ok (search "0 of 8 files" text) text)
           (ok (< seconds 3) (format nil "~,2F s" seconds))))))
    (let ((text (call "source-find-definitions" "symbol" "idx:target")))
      (ok (search "target.lisp" text) text)
      (ng (search "PARTIAL" text) text))))

(deftest scans-leave-out-skipped-directories
  (with-project (root)
    (write-project-file root "a.lisp" "(defun a () 1)")
    (write-project-file root "x/node_modules/b.lisp" "(defun b () 1)")
    (write-project-file root "copies/c.lisp" "(defun c () 1)")
    (write-project-file root "x/copies/d.lisp" "(defun d () 1)")
    (flet ((names ()
             (mapcar #'pathname-name (lisp-mcp::project-files :state (lisp-mcp::make-state :root root)))))
      (ok (equal '("a" "c" "d") (names)))
      (let ((lisp-mcp::*skipped-directories*
              (list (namestring (merge-pathnames "copies/" (truename root))))))
        (ok (equal '("a" "d" "b") (names)) "a path leaves out that directory")))
    (ok (search "defun b" (call "source-read" "path" "x/node_modules/b.lisp" "locator" "defun b")))))

(deftest a-repository-ends-where-a-nested-one-starts
  ;; #213: a workspace that is a repository itself holds other checkouts
  (with-project (root)
    (index-project root :files 2)
    (write-project-file root "repo/lane/.git" "gitdir: elsewhere")
    (write-project-file root "repo/lane/other.lisp" (format nil "(in-package #:idx)~%(defun nested () 1)~%"))
    (backdate-tree root)
    (multiple-value-bind (text read)
        (watched (lambda () (edit "op" "replace" "path" "repo/src/f1.lisp" "locator" "defun f1" "code" "(defun f1 () 1)")))
      (ok (search "Wrote" text) text)
      (ng (member "other.lisp" read :test #'string=) (format nil "read ~{~A~^ ~}" read)))
    (ok (search "other.lisp" (call "source-find-definitions" "symbol" "idx:nested"))
        "a search of the root still finds it")))
