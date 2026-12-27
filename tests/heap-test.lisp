(in-package #:lisp-mcp/tests)

;;; lisp-mcp#137: source-check on a file in no repository read every Lisp file
;;; under the root. With the root a home directory (16k files, 159 MB of
;;; source, about 25 times that as parsed sources) the heap ran out and the
;;; server died. A project scan now has a read budget: a byte limit and a
;;; heap check; the files past it are left out with a note.

(defparameter *issue-137-file*
  "(in-package :cl-user)

(defun plain (x) (1+ x))

(defvar *m* #w(module (func $f (result i32) (i32.const 0x1))))

(defun after (y) (* 2 y))
")

(defun write-plain-files (root n)
  "N plain files under ROOT/other/, in no repository."
  (dotimes (i n)
    (write-project-file root (format nil "other/f~3,'0D.lisp" i)
                        (format nil "(defun f~D (x) (list x ~D))~%(defmacro m~D (&body b) `(progn ,@b))~%" i i i))))

(deftest issue-137-file-is-checked
  (with-project (root)
    (write-project-file root "probe.lisp" *issue-137-file*)
    (let ((out (call "source-check" "path" "probe.lisp")))
      (ok (search "note opaque-syntax" out) out)
      (ok (not (search "error" out)) out)
      (ok (not (search "skipped" out)) "a small project is read whole"))))

(deftest project-scan-stops-at-read-limit
  (with-project (root)
    (write-project-file root "probe.lisp" *issue-137-file*)
    (write-plain-files root 40)
    (let* ((lisp-mcp::*project-read-limit* 600)
           (lisp-mcp::*files-read* (list '()))
           (out (call "source-check" "path" "probe.lisp"))
           (read (first lisp-mcp::*files-read*)))
      (ok (search "note opaque-syntax" out) "the file itself is still checked")
      (ok (search "project read limit" out) out)
      (ok (< (length read) 20) (format nil "read ~D files of 41" (length read))))))

(deftest project-scan-stops-when-heap-is-full
  (with-project (root)
    (write-project-file root "probe.lisp" *issue-137-file*)
    (write-plain-files root 5)
    (let* ((lisp-mcp::*project-heap-fraction* 0)
           (out (call "source-check" "path" "probe.lisp")))
      (ok (search "note opaque-syntax" out))
      (ok (search "heap is nearly full" out) out))))

(deftest edits-learn-indentation-from-the-index
  ;; the 0.22.0 crash: an edit learning &body macros parsed every macro file
  ;; of the root at once (INDENTATION-SOURCES). #213: the index keeps the heads
  (with-project (root)
    (write-project-file root "probe.lisp" *issue-137-file*)
    (write-plain-files root 40)
    (edit "op" "replace" "path" "probe.lisp" "locator" "(defun after ___)" "code" "(defun after (y) (* 3 y))")
    (ok (search "(* 3 y)" (file-text root "probe.lisp")))
    (ok (search "#w(module (func $f (result i32) (i32.const 0x1)))" (file-text root "probe.lisp")))
    (let* ((lisp-mcp::*state* (lisp-mcp::server-state *server*))
           (entries (lisp-mcp::index-scope root))
           (lisp-mcp::*files-read* (list '())))
      (ok (plusp (length (lisp-mcp::indentation-sources entries))))
      (ok (null (first lisp-mcp::*files-read*)) "learning reads no file"))))

(deftest heap-guard-stops-a-consing-call
  ;; #139: a call that keeps consing is stopped with a tool error before the
  ;; heap is full, and the next call runs. The limit is set 200 MB above what
  ;; is in use now (globally: the guard runs in the finalizer thread); the call
  ;; gives up on its own at 800 MB, so a broken guard fails the test instead
  ;; of the image.
  #+sbcl
  (let ((retained 0)
        (old lisp-mcp::*heap-limit-fraction*))
    (sb-ext:gc :full t)
    (setf lisp-mcp::*heap-limit-fraction*
          (/ (+ (sb-kernel:dynamic-usage) (* 200 (expt 2 20))) (sb-ext:dynamic-space-size)))
    (unwind-protect
         (let* ((handler (lisp-mcp::capability-handler
                          "cons-a-lot"
                          (lambda (args)
                            (declare (ignore args))
                            (let ((keep '()))
                              (loop while (< retained (* 800 (expt 2 20)))
                                    do (push (make-array 100000 :element-type '(unsigned-byte 64)) keep)
                                       (incf retained (* 8 100000)))
                              (length keep)))))
                (error (handler-case (progn (funcall handler nil) nil)
                         (lisp-mcp::resource-exhausted (e) e))))
           (ok error (format nil "stopped after ~D MB" (round retained (expt 2 20))))
           (ok (< retained (* 800 (expt 2 20))) "before its own bound")
           (ok (typep (and error (lisp-mcp::resource-exhausted-cause error)) 'lisp-mcp::heap-limit-reached))
           (ok (search "to keep the server up" (princ-to-string error)) (princ-to-string error)))
      (setf lisp-mcp::*heap-limit-fraction* old))
    (sb-ext:gc :full t)
    (ok (equal "ok" (funcall (lisp-mcp::capability-handler "after" (lambda (args) (declare (ignore args)) "ok")) nil))
        "the next call runs")
    (ok (zerop (hash-table-count lisp-mcp::*running-calls*)) "no call left counted"))
  #-sbcl (skip "the heap guard is SBCL only"))

;;; #192: source-find-references kept the parsed source of every file that
;;; names the symbol (about 25 times its size each): a few such calls at once on
;;; a root of many repositories ran the heap out inside a GC, which ends the
;;; process. A search holds one parsed file at a time, and stops at a time limit
;;; or when the heap has little room; the answer then says that it is partial.

(defun write-naming-files (root n)
  "N files under ROOT/repo/ that name idx:target."
  (index-project root :files 2)
  (dotimes (i n)
    (write-project-file root (format nil "repo/src/user~D.lisp" i)
                        (format nil "(in-package #:idx)~%~%(defun user~D () (target))~%" i))))

(deftest search-holds-one-parsed-file-at-a-time
  #+sbcl
  (with-project (root)
    (write-naming-files root 20)
    (let ((pointers '()) (most 0)
          (entries (lisp-mcp::index-scope (lisp-mcp::state-root lisp-mcp::*state*) :keep nil)))
      (lisp-mcp::map-sources-naming
       (lambda (source)
         (sb-ext:gc :full t)
         (setf most (max most (count-if #'sb-ext:weak-pointer-value pointers)))
         (push (sb-ext:make-weak-pointer source) pointers))
       entries "TARGET" (constantly nil))
      (ok (> (length pointers) 20) (format nil "~D files searched" (length pointers)))
      ;; the stack is scanned conservatively: a stale reference or two may stay
      (ok (<= most 4) (format nil "at most ~D earlier files still held" most))))
  #-sbcl (skip "weak pointers and a full GC of SBCL"))

(deftest search-past-its-time-limit-is-partial
  (with-project (root)
    (write-naming-files root 5)
    (dolist (tool '("source-find-references" "source-find-definitions" "source-packages"))
      (progv '(lisp-mcp::*search-seconds*) '(0)
        (let ((out (if (string= tool "source-packages") (call tool) (call tool "symbol" "idx:target"))))
          (ok (search "PARTIAL" out) out)
          (ok (search "time limit" out) tool))))
    ;; a partial package model is not kept for the next call
    (let ((out (call "source-find-references" "symbol" "idx:target")))
      (ok (not (search "PARTIAL" out)) "a search in time is complete")
      (ok (search "references to IDX:TARGET" out) out)
      (ok (search "repo/src/user4.lisp" out)))))

(deftest search-with-a-full-heap-is-partial
  (with-project (root)
    (write-naming-files root 5)
    (let* ((lisp-mcp::*project-heap-fraction* 0)
           (out (call "source-find-references" "symbol" "idx:target")))
      (ok (search "PARTIAL" out) out)
      (ok (search "heap" out)))))

(deftest heap-limits-leave-room-for-the-copying-gc
  ;; a GC copies what lives: past half of the dynamic space it may not fit
  (ok (<= lisp-mcp::*heap-limit-fraction* 1/2))
  (ok (< lisp-mcp::*project-heap-fraction* lisp-mcp::*heap-limit-fraction*)
      "a search ends itself before the guard stops every call"))

(deftest file-in-no-repository-reads-a-narrow-scope
  ;; #138: a file with no .git above it read the whole root, every Lisp file
  ;; under a home-directory root
  (with-project (root)
    (let ((lisp-mcp::*state* (lisp-mcp::server-state *server*)))
      (flet ((scope-p (name directory)
               (equal (namestring (lisp-mcp::project-directory (truename (merge-pathnames name root))))
                      (namestring (truename (merge-pathnames directory root))))))
        (write-project-file root "loose/probe.lisp" *issue-137-file*)
        (write-plain-files root 6)
        (ok (scope-p "loose/probe.lisp" "") "a small root is read whole, as before")
        (let ((lisp-mcp::*no-repository-file-limit* 3))
          (ok (scope-p "loose/probe.lisp" "loose/") "a big root: the file's own directory")
          (write-project-file root "sys/sys.asd" "(defsystem \"sys\")")
          (write-project-file root "sys/src/a.lisp" "(defun a () 1)")
          (ok (scope-p "sys/src/a.lisp" "sys/") "the nearest directory with an .asd")
          (write-project-file root "repo/.git" "gitdir: elsewhere")
          (write-project-file root "repo/sub/x.asd" "(defsystem \"x\")")
          (write-project-file root "repo/sub/b.lisp" "(defun b () 2)")
          (ok (scope-p "repo/sub/b.lisp" "repo/") "a repository still wins"))))))

(deftest no-repository-check-lists-no-more-than-the-limit
  ;; #138: deciding the scope stops listing once the root has more files than the limit
  (with-project (root)
    (write-project-file root "loose/probe.lisp" *issue-137-file*)
    (write-plain-files root 40)
    (let* ((lisp-mcp::*no-repository-file-limit* 5)
           (lisp-mcp::*files-read* (list '()))
           (out (call "source-check" "path" "loose/probe.lisp"))
           (read (first lisp-mcp::*files-read*)))
      (ok (search "note opaque-syntax" out) out)
      (ok (not (search "skipped" out)) "nothing to skip in its own directory")
      (ok (notany (lambda (f) (search "/other/" (namestring f))) read)
          (format nil "read ~{~A~^, ~}" read)))))
