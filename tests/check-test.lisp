(in-package #:lisp-mcp/tests)

;;; lisp-check (lisp-mcp/check, #42): the command line over fixture files.

(defun check-fixture (name)
  (asdf:system-relative-pathname "lisp-mcp" (format nil "tests/check/fixtures/~A" name)))

(defun lisp-check (directory &rest args)
  "Run lisp-check ARGS in DIRECTORY. → (values exit-status stdout stderr)."
  (let ((out (make-string-output-stream)) (err (make-string-output-stream)))
    (values (uiop:with-current-directory (directory)
              (lisp-mcp/check:run args :output out :error-output err))
            (get-output-stream-string out)
            (get-output-stream-string err))))

(defun fixtures-directory ()
  (uiop:pathname-directory-pathname (check-fixture "findings.lisp")))

(defun dedent (text)
  "TEXT with every line's leading blanks removed."
  (let ((lines (uiop:split-string text :separator '(#\Newline))))
    (format nil "~{~A~^~%~}" (mapcar (lambda (l) (string-left-trim " " l)) lines))))

(deftest lisp-check-findings
  (multiple-value-bind (status out) (lisp-check (fixtures-directory) "check" "findings.lisp")
    (ok (eql 1 status) "findings: exit 1")
    (ok (search "findings.lisp:3:1: note: CHECK-FIXTURE exports NOWHERE, which no analysed file defines [undefined-export]" out))
    (ok (search "findings.lisp:13:1: note: Exported defun UNDOCUMENTED has no docstring [missing-docstring]" out))
    (ok (search "findings.lisp:13:24: warning: Variable Y is never used [unused-variable]" out))
    (ok (search "1 file checked, 3 findings" out)))
  (multiple-value-bind (status out) (lisp-check (fixtures-directory) "check" "--rules" "unused-variable" "findings.lisp")
    (ok (eql 1 status))
    (ok (search "1 file checked, 1 finding" out) "--rules picks the rules"))
  (ok (eql 0 (lisp-check (fixtures-directory) "check" "--rules" "none" "findings.lisp")))
  (multiple-value-bind (status out) (lisp-check (fixtures-directory) "check" "formatted.lisp")
    (ok (eql 0 status) "a clean file: exit 0")
    (ok (search "1 file checked, 0 findings" out))))

(deftest lisp-check-json
  (multiple-value-bind (status out) (lisp-check (fixtures-directory) "check" "--json" ".")
    (ok (eql 1 status))
    (let* ((doc (json-protocol:decode out))
           (findings (coerce (gethash "findings" doc) 'list)))
      (ok (eql 2 (gethash "files" doc)) "a directory: its .lisp files")
      (ok (equal '("undefined-export" "missing-docstring" "unused-variable")
                 (mapcar (lambda (f) (gethash "rule" f)) findings)))
      (let ((unused (third findings)))
        (ok (equal "findings.lisp" (gethash "file" unused)))
        (ok (eql 13 (gethash "line" unused)))
        (ok (eql 24 (gethash "column" unused)))
        (ok (equal "warning" (gethash "severity" unused)))))))

(deftest lisp-check-reader-problems
  (with-project (root)
    (write-project-file root "bad.lisp" (format nil "(defun f ()~%  1))~%"))
    (multiple-value-bind (status out) (lisp-check root "check" "bad.lisp")
      (ok (eql 1 status))
      (ok (search "bad.lisp:2:" out) "the stray paren's line")
      (ok (search "error:" out)))
    (multiple-value-bind (status out) (lisp-check root "format" "--write" "bad.lisp")
      (ok (eql 1 status) "format leaves a file it cannot read")
      (ok (search "bad.lisp: skipped: reader problems" out)))))

(deftest lisp-check-format
  (let ((clean (alexandria:read-file-into-string (check-fixture "formatted.lisp") :external-format :utf-8)))
    (multiple-value-bind (status out) (lisp-check (fixtures-directory) "format" "--check" ".")
      (ok (eql 0 status) "the fixtures are formatted")
      (ok (search "2 files, 0 to reformat" out)))
    (with-project (root)
      (write-project-file root "src/messy.lisp" (dedent clean))
      (multiple-value-bind (status out) (lisp-check root "format" "--diff" "src")
        (ok (eql 1 status) "unformatted: exit 1")
        (ok (search (format nil "~A: not formatted" (uiop:native-namestring "src/messy.lisp")) out)
            "a native name relative to the current directory")
        (ok (search "+  (let ((sum 0))" out) "--diff shows the change"))
      (ok (string= (dedent clean)
                   (alexandria:read-file-into-string (merge-pathnames "src/messy.lisp" root) :external-format :utf-8))
          "--check writes nothing")
      (multiple-value-bind (status out) (lisp-check root "format" "--write" "src")
        (ok (eql 0 status))
        (ok (search "1 reformatted" out)))
      (ok (string= clean (alexandria:read-file-into-string (merge-pathnames "src/messy.lisp" root)
                                                           :external-format :utf-8))
          "--write restores the formatted text")
      (ok (eql 0 (lisp-check root "format" "src")) "formatting is idempotent"))))

(deftest lisp-check-format-is-idempotent-on-own-sources
  (let ((files (lisp-mcp/check:source-files
                (list (asdf:system-relative-pathname "lisp-mcp" "src/")
                      (asdf:system-relative-pathname "lisp-mcp" "tests/")))))
    (ok (> (length files) 20))
    (dolist (file files)
      (let* ((text (alexandria:read-file-into-string file :external-format :utf-8))
             (once (lisp-mcp/check:format-source text)))
        (when once
          (ok (string= once (lisp-mcp/check:format-source once))
              (format nil "~A: formatting twice changes nothing" (file-namestring file))))))))

(deftest lisp-check-usage
  (dolist (args '(("nonesuch") () ("check") ("check" "--frobnicate" ".")
                  ("check" "--rules" "no-such-rule" ".") ("format" "--check" "--write" ".")
                  ("check" "no/such/file.lisp")))
    (multiple-value-bind (status out err) (apply #'lisp-check (fixtures-directory) args)
      (declare (ignore out))
      (ok (eql 2 status) (format nil "~S: exit 2" args))
      (ok (search "Usage: lisp-check" err) (format nil "~S: usage on stderr" args)))))
