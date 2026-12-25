(in-package #:lisp-mcp/tests)

;;; #172: read-only roots. Source tools that only read accept a path inside
;;; one; edit stays bound to the session's root; source-find-* do not scan them.

(defun call-with-read-root (function)
  "Call FUNCTION with ROOT (the project, *SERVER* rooted there with LIB as a
read root) and LIB, a directory outside it holding lib.lisp."
  (rove-fixtures:with-fixture (lib project-root)
    (with-open-file (out (merge-pathnames "lib.lisp" lib) :direction :output :if-exists :supersede)
      (format out "(in-package #:cl-user)~%~%(defun read-root-fn ()~%  :from-lib)~%"))
    (rove-fixtures:with-fixture (root project-root)
      (let ((*server* (lisp-mcp:make-lisp-mcp-server :root root :read-roots (list (truename lib)))))
        (funcall function root lib)))))

(defun lib-path (lib)
  ;; the true name: a path through a symlink (macOS /var) is another matter
  (namestring (truename (merge-pathnames "lib.lisp" lib))))

(deftest read-root-sources-are-readable
  (call-with-read-root
   (lambda (root lib)
     (declare (ignore root))
     (multiple-value-bind (text error-p) (call "source-outline" "path" (lib-path lib))
       (ok (not error-p) text)
       (ok (search "defun read-root-fn" text) text))
     (multiple-value-bind (text error-p) (call "source-read" "path" (lib-path lib) "locator" "(defun read-root-fn ___)")
       (ok (not error-p) text)
       (ok (search ":from-lib" text) text))
     (multiple-value-bind (text error-p) (call "source-check" "path" (lib-path lib))
       (ok (not error-p) text)))))

(deftest read-root-refuses-edits
  (call-with-read-root
   (lambda (root lib)
     (declare (ignore root))
     (let ((before (uiop:read-file-string (lib-path lib))))
       (multiple-value-bind (text error-p)
           (call "edit" "path" (lib-path lib)
                 "edits" (vector (mcp:json-object "op" "replace" "locator" "(defun read-root-fn ___)"
                                                  "code" "(defun read-root-fn () :changed)")))
         (ok error-p "an edit in a read root is a tool error")
         (ok (search "read-only" text) text))
       (ok (equal before (uiop:read-file-string (lib-path lib))) "the file is unchanged")))))

(deftest read-root-refusal-is-exported
  ;; #180: an in-process caller names the read-only refusal by its exported class
  (call-with-read-root
   (lambda (root lib)
     (let* ((lisp-mcp:*state* (lisp-mcp:make-state :root root :read-roots (list (truename lib))))
            (c (handler-case (progn (lisp-mcp:resolve-project-path (lib-path lib)) nil)
                 (lisp-mcp:path-in-read-only-root (c) c))))
       (unwind-protect
            (progn
              (ok (typep c 'lisp-mcp:path-in-read-only-root) "a :write path in a read root")
              (ok (typep c 'lisp-mcp:path-outside-root) "still a path-outside-root")
              (ok (and c (equal (namestring (truename lib)) (lisp-mcp:offending-read-root c)))
                  "offending-read-root names the read root")
              (ok (eq :external (nth-value 1 (find-symbol "OFFENDING-READ-ROOT" "LISP-MCP"))))
              (ok (lisp-mcp:resolve-project-path (lib-path lib) :access :read) ":read takes it"))
         (lisp-mcp:close-state lisp-mcp:*state*))))))

(deftest read-roots-are-not-scanned
  (call-with-read-root
   (lambda (root lib)
     (declare (ignore lib))
     (write-project-file root "own.lisp" (format nil "(in-package #:cl-user)~%(defun own-fn () 1)~%"))
     (let ((text (call "source-find-definitions" "symbol" "cl-user::read-root-fn")))
       (ok (not (search "lib.lisp" text)) text)))))

(deftest outside-every-root-is-refused
  ;; without :read-roots a path outside the project is refused, as before
  (rove-fixtures:with-fixture (lib project-root)
    (with-open-file (out (merge-pathnames "lib.lisp" lib) :direction :output :if-exists :supersede)
      (format out "(defun read-root-fn () 1)~%"))
    (with-project (root)
      (multiple-value-bind (text error-p) (call "source-read" "path" (lib-path lib) "locator" "(defun read-root-fn ___)")
        (ok error-p)
        (ok (search "outside" text) text)))))

(deftest read-root-command-line
  (ok (equal (getf (parse-with '("--read-root" "/a" "--read-root" "/b")) :read-root) '("/a" "/b")))
  (ok (null (getf (parse-with '()) :read-root)) "none by default")
  (ok (search "--read-root" (with-output-to-string (*standard-output*)
                              (lisp-mcp:main :args '("--help"))))))
