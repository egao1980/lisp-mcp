(in-package #:lisp-mcp/tests)

(defparameter *demo*
  "(defpackage #:demo (:use #:cl) (:export #:frob))
(in-package #:demo)

(defun frob (x)
  \"Frob X.\"
  (let ((unused 1))
    (+ x 1)))

(defun caller () (frob 2))
")

(deftest catalog-has-annotated-tools
  ;; 0.14.0: the whole catalog, not what a server with no connection lists
  (let ((lisp-mcp::*tool-list* :all))
    (with-project (root)
      (let ((tools (mcp:list-tools *server*)))
        (ok (>= (length tools) 40))
        (ok (find "edit" tools :key #'mcp:mcp-tool-name :test #'string=))
        (let ((read (find "source-read" tools :key #'mcp:mcp-tool-name :test #'string=)))
          (ok (eq t (gethash "readOnlyHint" (mcp:mcp-tool-annotations read)))))))))

(deftest outline-read-check
  (with-project (root)
    (write-project-file root "src/demo.lisp" *demo*)
    (let ((outline (call "source-outline" "path" "src/demo.lisp")))
      (ok (search "defun frob (x)" outline))
      (ok (search "path:2" outline)))
    (let ((form (call "source-read" "path" "src/demo.lisp" "locator" "defun caller")))
      (ok (search "(defun caller () (frob 2))" form)))
    (let ((check (call "source-check" "path" "src/demo.lisp")))
      (ok (search "unused-variable" check))
      (ok (search "UNUSED" check)))
    (multiple-value-bind (text error) (call "source-read" "path" "../outside.lisp")
      (ok error)
      (ok (search "outside the project root" text)))))

(defparameter *branches*
  "(in-package #:cl-user)

#+sbcl (defun impl () :sbcl)

#-sbcl (defun impl () :other)
")

(deftest reader-conditional-branches-survive
  "lisp-source-protocol#9: every #+/#- branch is outlined, located and written,
whatever the server's own features."
  (with-project (root)
    (write-project-file root "branches.lisp" *branches*)
    (let ((outline (call "source-outline" "path" "branches.lisp")))
      (ok (search "#+sbcl defun impl ()  [path:1.1 (:nth 1 (defun impl ___))]" outline))
      (ok (search "#-sbcl defun impl ()  [path:2.1 (:nth -1 (defun impl ___))]" outline)))
    (ok (search "#-sbcl (defun impl () :other)" (call "source-read" "path" "branches.lisp" "locator" "path:2")))
    (multiple-value-bind (text error) (call "source-read" "path" "branches.lisp" "locator" "defun impl")
      (ok error "two definitions")
      (ok (search "path:2.1  under #-sbcl" text)))
    (let ((dry (edit "op" "insert" "path" "branches.lisp" "locator" "path:2"
                     "code" "#+sbcl (list :plus) #-sbcl (list :minus)" "dry_run" t)))
      (ok (search "+#+sbcl (list :plus)" dry))
      (ok (search "+#-sbcl (list :minus)" dry)))
    (edit "op" "insert" "path" "branches.lisp" "locator" "path:2"
          "code" "#+sbcl (list :plus) #-sbcl (list :minus)")
    (edit "op" "replace" "path" "branches.lisp" "locator" "path:2.1.3" "code" ":ecl")
    (edit "op" "delete" "path" "branches.lisp" "locator" "path:1.1")
    (ok (equal (uiop:read-file-string (merge-pathnames "branches.lisp" root))
               (format nil "(in-package #:cl-user)~%~%#-sbcl (defun impl () :ecl)~%~%#+sbcl (list :plus)~%~%#-sbcl (list :minus)~%")))
    (ok (search "clean (4 top-level forms" (call "source-check" "path" "branches.lisp" "rules" "none")))))

(deftest edits-on-feature-expressions
  "lisp-mcp#100: replace on a #+/#- feature expression writes it; insert and
delete there are refused; forms under #+/#- still edit."
  (with-project (root)
    (write-project-file root "f.lisp"
                        (format nil "(in-package #:cl-user)~%~%#-(or cmucl dotcl) (defun impl () :other)~%~%(defun g ()~%  #+sbcl (list 1)~%  2)~%"))
    (multiple-value-bind (text error)
        (edit "op" "replace" "path" "f.lisp" "locator" "path:1.0" "code" "(or cmucl dotcl abcl)")
      (ok (not error) text))
    (multiple-value-bind (text error)
        (edit "op" "replace" "path" "f.lisp" "locator" "line:6:4" "code" "(or sbcl ecl)")
      (ok (not error) text))
    (multiple-value-bind (text error) (edit "op" "delete" "path" "f.lisp" "locator" "path:1.0")
      (ok error)
      (ok (search "feature-conditional prefix" text)))
    (multiple-value-bind (text error)
        (edit "op" "insert" "path" "f.lisp" "locator" "path:1.0" "code" "abcl")
      (ok error)
      (ok (search "feature-conditional prefix" text)))
    (edit "op" "replace" "path" "f.lisp" "locator" "path:2.3.1" "code" "(list 3)")
    (edit "op" "insert" "path" "f.lisp" "locator" "path:1.1" "code" "(defun more () 1)")
    (edit "op" "delete" "path" "f.lisp" "locator" "path:1.1")
    (ok (equal (uiop:read-file-string (merge-pathnames "f.lisp" root))
               (format nil "(in-package #:cl-user)~%~%(defun more () 1)~%~%(defun g ()~%  #+(or sbcl ecl) (list 3)~%  2)~%")))))

(defparameter *commented-code*
  ";;; Section comment before the first inserted form.

(defun probe-b ()
  ;; inner comment
  2)

;;; Comment between forms.

(defun probe-c () 3)")

(deftest inserted-comments-reach-the-file
  "lisp-mcp#28 (lisp-source-protocol#11): edit-insert keeps the comments of its code."
  (with-project (root)
    (write-project-file root "probe.lisp" (format nil "(defun probe-a () 1)~%"))
    (let ((dry (edit "op" "insert" "path" "probe.lisp" "locator" "defun probe-a"
                     "code" *commented-code* "dry_run" t "verbose" t)))
      (ok (search "+;;; Section comment before the first inserted form." dry))
      (ok (search "+;;; Comment between forms." dry)))
    (edit "op" "insert" "path" "probe.lisp" "locator" "defun probe-a" "code" *commented-code*)
    (ok (equal (uiop:read-file-string (merge-pathnames "probe.lisp" root))
               (format nil "(defun probe-a () 1)~%~%~A~%" *commented-code*)))))

(defparameter *labels-file*
  "(defun outer (ret)
  (labels ((touch ()
             (setf ret 2)))
    (touch)))
")

(deftest local-definitions-keep-their-layout
  "lisp-source-protocol#14, #15: a binding inserted first goes on its own line,
COND clauses and LABELS bodies indent as SLIME does, and a trailing comment
goes after the closing parens."
  (with-project (root)
    (write-project-file root "outer.lisp" *labels-file*)
    (edit "op" "insert" "path" "outer.lisp" "locator" "path:0.3.1.0" "where" "before"
          "code" (format nil "(route-hop ()~%\"Doc.\"~%(cond~%((plusp ret) :ok)~%(t :error)))"))
    (edit "op" "replace" "path" "outer.lisp" "locator" "path:0.3.1.1"
          "code" (format nil "(touch ()~%(setf ret 3)) ; now 3"))
    (ok (equal (uiop:read-file-string (merge-pathnames "outer.lisp" root))
               "(defun outer (ret)
  (labels ((route-hop ()
             \"Doc.\"
             (cond
               ((plusp ret) :ok)
               (t :error)))
           (touch ()
             (setf ret 3))) ; now 3
    (touch)))
"))
    (ok (search "clean" (call "source-check" "path" "outer.lisp" "rules" "none")))))

(deftest broken-file-is-reported
  (with-project (root)
    (write-project-file root "broken.lisp" (format nil "(defun a (x)~%  (let ((y 1))~%    (+ x y))~%~%(defun b () 2)~%"))
    (let ((check (call "source-check" "path" "broken.lisp" "rules" "none")))
      (ok (search "imbalance missing-close" check))
      (ok (search "suggested fix at 3:" check)))
    (edit "op" "repair" "path" "broken.lisp")
    (ok (search "clean" (call "source-check" "path" "broken.lisp" "rules" "none")))))

(deftest structural-edits
  (with-project (root)
    (write-project-file root "src/demo.lisp" *demo*)
    (multiple-value-bind (text error)
        (edit "op" "replace" "path" "src/demo.lisp" "locator" "defun caller" "code" "(defun caller () (frob 3")
      (ok error "unbalanced code is refused")
      (ok (search "balanced" text)))
    (let ((dry (edit "op" "replace" "path" "src/demo.lisp" "locator" "defun caller"
                     "code" "(defun caller () (frob 3))" "dry_run" t)))
      (ok (search "Dry run" dry))
      ;; the operation and a real hash, not the path and the operation name
      (ok (search (format nil "0 replace \"defun caller\" src/demo.lisp~%Dry run, nothing written to src/demo.lisp; new file hash ") dry))
      (let ((at (+ (search "new file hash " dry) (length "new file hash "))))
        (ok (every (lambda (c) (digit-char-p c 16)) (subseq dry at (+ at 16)))))
      (ok (search "+(defun caller () (frob 3))" dry)))
    (ok (search "(frob 2)" (uiop:read-file-string (merge-pathnames "src/demo.lisp" root))))
    (multiple-value-bind (text error)
        (edit "op" "replace" "path" "src/demo.lisp" "locator" "defun caller" "code" "(defun caller () 0)"
              "expected_hash" "0000000000000000")
      (ok error)
      (ok (search "re-read" text)))
    (edit "op" "insert" "path" "src/demo.lisp" "locator" "defun caller" "code" "(defun added () :ok)")
    (edit "op" "wrap" "path" "src/demo.lisp" "locator" "path:3.3" "head" "progn")
    (edit "op" "rename-symbol" "symbol" "demo:frob" "new_name" "twiddle")
    (edit "op" "add-export" "path" "src/demo.lisp" "package" "demo" "symbol" "added")
    (let ((text (uiop:read-file-string (merge-pathnames "src/demo.lisp" root))))
      (ok (search "(:export #:twiddle #:added)" text))
      (ok (search "(defun twiddle (x)" text))
      (ok (search (format nil "(defun caller () (progn (twiddle 2)))~%~%(defun added () :ok)") text)))
    (ok (search "clean" (call "source-check" "path" "src/demo.lisp" "rules" "none")))
    (edit "op" "new-file" "path" "src/new.lisp" "code" "(in-package #:demo)")
    (ok (probe-file (merge-pathnames "src/new.lisp" root)))
    (ok (nth-value 1 (edit "op" "new-file" "path" "src/new.lisp" "code" "(x)")) "no overwrite")))

(deftest rename-symbol-across-files
  ;; #168: an exported symbol used in src/ and tests/, unqualified, with its
  ;; package prefix and through a package-local nickname: every file renamed
  (with-project (root)
    (write-project-file root "wire.asd" "(defsystem \"wire\" :pathname \"src\" :components ((:file \"package\") (:file \"a\")))")
    (write-project-file root "src/package.lisp" "(defpackage #:wire (:use #:cl) (:nicknames #:stack-wire) (:export #:make-thing))")
    (write-project-file root "src/a.lisp" (format nil "(in-package #:wire)~%~%(defun make-thing (x) (list x))~%~%(defun other () (make-thing 1))~%"))
    (write-project-file root "tests/package.lisp" "(defpackage #:wire/tests (:use #:cl #:wire) (:local-nicknames (#:w #:wire)))")
    (write-project-file root "tests/t.lisp" (format nil "(in-package #:wire/tests)~%~%(defun t1 () (make-thing 2))~%~%(defun t2 () (wire:make-thing 3))~%~%(defun t3 () (w:make-thing 4))~%~%(defun t4 () (stack-wire:make-thing 5))~%"))
    (multiple-value-bind (text error) (edit "op" "rename-symbol" "symbol" "wire:make-thing" "new_name" "build-thing")
      (ng error text)
      (ok (search "3 files" text) text))
    (ok (search "(:export #:build-thing)" (project-text root "src/package.lisp")))
    (ok (search "(defun build-thing (x)" (project-text root "src/a.lisp")))
    (ok (search "(defun other () (build-thing 1))" (project-text root "src/a.lisp")))
    (let ((tests (project-text root "tests/t.lisp")))
      (ok (search "(build-thing 2)" tests))
      (ok (search "(wire:build-thing 3)" tests))
      (ok (search "(w:build-thing 4)" tests))
      (ok (search "(stack-wire:build-thing 5)" tests))
      (ng (search "make-thing" tests) tests))))

(deftest absolute-path-through-a-symlink-inside-the-root
  ;; #175: an absolute path that reaches the root through a symlink (macOS
  ;; /var -> /private/var) names a file inside it
  (if (uiop:os-windows-p)
      (skip "symlinks need a privilege on Windows")
      (with-project (root)
        (write-project-file root "src/a.lisp" (format nil "(defun via-link ()~%  :inside)~%"))
        (rove-fixtures:with-fixture (other project-root)
          (rove-fixtures:with-fixture (outside project-root)
            (write-project-file outside "x.lisp" "(defun x () 1)")
            (let ((link (merge-pathnames "link" other))
                  (out-link (merge-pathnames "out" (truename root))))
              (cl-stack-pathlib:create-symlink link (truename root))
              (cl-stack-pathlib:create-symlink out-link (truename outside))
              ;; the links go first: removing a directory must not walk into another
              (unwind-protect
                   (let ((path (format nil "~A/src/a.lisp" (namestring link))))
                     (multiple-value-bind (text error-p) (call "source-read" "path" path "locator" "(defun via-link ___)")
                       (ok (not error-p) text)
                       (ok (search ":inside" text) text))
                     (multiple-value-bind (text error-p) (call "source-outline" "path" path)
                       (ok (not error-p) text))
                     (let ((text (edit "op" "new-file" "path" (format nil "~A/src/b.lisp" (namestring link))
                                       "code" "(defun made-via-link () 1)")))
                       (ok (search "Wrote" text) text)
                       (ok (probe-file (merge-pathnames "src/b.lisp" root)) "a new file through the link lands in the root"))
                     ;; a link inside the root to somewhere outside stays outside
                     (multiple-value-bind (text error-p)
                         (call "source-read" "path" (format nil "~A/x.lisp" (namestring out-link)) "locator" "(defun x ___)")
                       (ok error-p text)
                       (ok (search "outside" text) text)))
                (cl-stack-pathlib:unlink link :missing-ok t)
                (cl-stack-pathlib:unlink out-link :missing-ok t))))))))

(deftest issue-208-new-file-does-not-leave-the-root-through-a-link
  "A file not made yet is judged by the directory it would land in."
  (if (uiop:os-windows-p)
      (skip "symlinks need a privilege on Windows")
      (with-project (root)
        (rove-fixtures:with-fixture (outside project-root)
          (let ((directory-link (merge-pathnames "out" (truename root)))
                (file-link (merge-pathnames "dangling.lisp" (truename root))))
            (cl-stack-pathlib:create-symlink directory-link (truename outside))
            (cl-stack-pathlib:create-symlink file-link (merge-pathnames "evil.lisp" (truename outside)))
            (unwind-protect
                 (progn
                   (dolist (path '("out/evil.lisp" "out/deep/er/evil.lisp" "dangling.lisp"))
                     (multiple-value-bind (text error-p)
                         (edit "op" "new-file" "path" path "code" "(evil)")
                       (ok error-p path)
                       (ok (or (search "outside the project root" text)
                               ;; a dangling link: PROBE-FILE finds the link itself on SBCL
                               (and (string= path "dangling.lisp") (search "exists; edit it instead" text)))
                           text)))
                   (ok (null (directory (merge-pathnames "**/*.*" (truename outside)))) "nothing lands outside"))
              (cl-stack-pathlib:unlink directory-link :missing-ok t)
              (cl-stack-pathlib:unlink file-link :missing-ok t)))))))

(deftest issue-209-the-server-reads-as-sbcl
  "The Lisp that hosts the server does not choose which #+ / #- branches the
source tools read."
  (let ((features (lisp-mcp:source-features '(:miser :miser-jit :common-lisp :arm64 :unix :asdf3))))
    (ok (subsetp '(:sbcl :common-lisp :arm64 :unix :asdf3 :sb-thread) features) (format nil "~S" features))
    (ng (intersection '(:miser :miser-jit) features) (format nil "~S" features)))
  #+sbcl (ok (eq *features* (lisp-mcp:source-features *features*)) "SBCL reads with its own features"))

(deftest static-references
  (with-project (root)
    (write-project-file root "src/demo.lisp" *demo*)
    (ok (search "3 references to DEMO:FROB" (call "source-find-references" "symbol" "demo:frob")))
    (ok (search "defun FROB" (call "source-find-definitions" "symbol" "frob" "package" "demo")))))

(deftest locator-syntax
  (ok (equal (lisp-mcp:parse-locator "path:0.2.1") '(:path 0 2 1)))
  (ok (equal (lisp-mcp:parse-locator "line:12:4") '(:line 12 :column 4)))
  (ok (equal (lisp-mcp:parse-locator "comment:12") '(:comment 12)))
  (ok (equal (lisp-mcp:parse-locator "comment:12-14") '(:comment 12 14)))
  (ok (equal (lisp-mcp:parse-locator "defmethod print-object (my-class t)")
             '(:definition "defmethod" "print-object" "(my-class t)")))
  (ok (equal (lisp-mcp:parse-locator "nonsense") '(:select (:child (:head "NONSENSE") :text "nonsense"))))
  ;; #24: junk after a locator is refused, not dropped
  (ok (signals (lisp-mcp:parse-locator "path:7 L18") 'lisp-mcp::bad-argument))
  (ok (signals (lisp-mcp:parse-locator "line:12x") 'lisp-mcp::bad-argument))
  (ok (signals (lisp-mcp:parse-locator "line:1:2:3") 'lisp-mcp::bad-argument))
  (let ((text (handler-case (lisp-mcp:parse-locator "defun parse-amount  path:5 L12")
                (lisp-mcp::bad-argument (c) (princ-to-string c)))))
    (ok (search "\"defun parse-amount\" or \"path:5\"" text) text))
  ;; a close-match line pasted back reads its quoted locator
  (ok (equal (lisp-mcp:parse-locator "\"defun frob\"  path:3, line 12") '(:definition "defun" "frob")))
  (ok (eq :pattern (first (lisp-mcp:parse-locator "(defun frob ___)  path:3, line 12"))) "a pasted result line")
  (ok (equal (lisp-mcp:parse-locator "  path:3 ") '(:path 3))))

(deftest top-level-comments-are-editable
  (with-project (root)
    (let ((path (write-project-file root "c.lisp"
                                    (format nil "(in-package #:cl-user)~%~%;;; Five sections~%~%(defun a () 1)~%~%;;; --- 3. mail~%~%(defun b () 2)~%"))))
      (let ((outline (call "source-outline" "path" "c.lisp")))
        (ok (search "comment ;;; Five sections  [comment:3]" outline))
        (ok (search "[comment:7]" outline)))
      (ok (search ";;; Five sections" (call "source-read" "path" "c.lisp" "locator" "comment:3")))
      (multiple-value-bind (text error-p)
          (edit "op" "replace" "path" "c.lisp" "locator" "line:3" "code" ";;; Four sections"
                "expected_hash" "0000000000000000")
        (ok error-p "the hash guard holds")
        (ok (search "changed since it was read" text)))
      (multiple-value-bind (text error-p) (edit "op" "replace" "path" "c.lisp" "locator" "comment:3" "code" ";;; Four sections")
        (ok (not error-p) text))
      (multiple-value-bind (text error-p) (edit "op" "delete" "path" "c.lisp" "locator" "comment:7")
        (ok (not error-p) text))
      (multiple-value-bind (text error-p) (edit "op" "replace" "path" "c.lisp" "locator" "comment:3" "code" "(x")
        (ok error-p text))
      (multiple-value-bind (text error-p) (edit "op" "delete" "path" "c.lisp" "locator" "comment:5")
        (ok error-p)
        (ok (search "No comment" text)))
      (ok (equal (alexandria:read-file-into-string path)
                 (format nil "(in-package #:cl-user)~%~%;;; Four sections~%~%(defun a () 1)~%~%(defun b () 2)~%"))))))

;;; #142, #114, #80, #81 (lisp-source-protocol 0.5.2), through the edit tool.
(deftest edits-around-comments-and-test-forms
  (with-project (root)
    (write-project-file root "a.lisp" (format nil "(in-package #:cl-user)~%~%(defun a () 1)~%~%(defun b () 2)  ; done~%~%(defun c () 3)~%~%;;; trailing~%"))
    (edit "op" "delete" "path" "a.lisp" "locator" "defun c")
    (edit "op" "replace" "path" "a.lisp" "locator" "defun b" "code" "(defun b () 22)  ; done")
    (multiple-value-bind (text error)
        (edit "op" "insert" "path" "a.lisp" "locator" "defun b" "where" "before" "code" ";;; Section B")
      (ok (not error) text))
    (edit "op" "insert" "path" "a.lisp" "locator" "defun b" "code" (format nil "(test b-works~%(is (= 22 (b))))"))
    (ok (equal (project-text root "a.lisp")
               (format nil "(in-package #:cl-user)~%~%(defun a () 1)~%~%;;; Section B~%~%(defun b () 22)  ; done~%~%(test b-works~%  (is (= 22 (b))))~%~%;;; trailing~%"))
        (project-text root "a.lisp"))))

(deftest move-and-reindent
  (with-project (root)
    (write-project-file root "src/demo.lisp" *demo*)
    (write-project-file root "src/other.lisp" (format nil "(in-package #:demo)~%~%(defun z () 0)~%"))
    ;; within a file
    (edit "op" "move" "path" "src/demo.lisp" "locator" "defun caller" "target_locator" "defun frob" "where" "before")
    (let ((text (uiop:read-file-string (merge-pathnames "src/demo.lisp" root))))
      (ok (< (search "(defun caller" text) (search "(defun frob" text))))
    ;; across files: both are written, and both stay clean
    (edit "op" "move" "path" "src/demo.lisp" "locator" "defun caller" "target_path" "src/other.lisp"
          "target_locator" "defun z")
    (ok (not (search "defun caller" (uiop:read-file-string (merge-pathnames "src/demo.lisp" root)))))
    (ok (search (format nil "(defun z () 0)~%~%(defun caller () (frob 2))")
                (uiop:read-file-string (merge-pathnames "src/other.lisp" root))))
    (ok (search "clean" (call "source-check" "path" "src/other.lisp" "rules" "none")))
    ;; replaced code is re-indented
    (edit "op" "replace" "path" "src/other.lisp" "locator" "defun z"
          "code" (format nil "(defun z ()~%(let ((a 1))~%(+ a~%1)))"))
    (ok (search (format nil "(defun z ()~%  (let ((a 1))~%    (+ a~%       1)))")
                (uiop:read-file-string (merge-pathnames "src/other.lisp" root))))))

(deftest project-macros-drive-indentation
  (with-project (root)
    (write-project-file root "src/macros.lisp"
                        (format nil "(in-package #:cl-user)~%~%(defmacro with-widget ((var) &body body) `(let ((,var 1)) ,@body))~%~%(defmacro define-thing2 (name kind spec &body body) (list name kind spec body))~%~%(defun use () nil)~%"))
    (edit "op" "replace" "path" "src/macros.lisp" "locator" "defun use"
          "code" (format nil "(defun use ()~%(define-thing2 a b c~%(body)))"))
    (ok (search (format nil "(define-thing2 a b c~%    (body))")
                (uiop:read-file-string (merge-pathnames "src/macros.lisp" root))))))

(deftest packages-tool
  (with-project (root)
    (write-project-file root "src/demo.lisp" *demo*)
    (write-project-file root "src/pkg.lisp"
                        "(uiop:define-package #:demo.util (:use #:cl) (:nicknames #:du) (:local-nicknames (#:a #:alexandria)) (:export #:x #:y))")
    (let ((text (call "source-packages")))
      (ok (search "DEMO  src/demo.lisp:1:" text))
      (ok (search "DEMO.UTIL (nicknames DU)" text))
      (ok (search "2 exports" text))
      (ok (search "A=ALEXANDRIA" text))
      (ok (search "src/pkg.lisp:1:" text)))))

(deftest cache-sees-external-changes
  (with-project (root)
    (write-project-file root "a.lisp" "(defun one () 1)")
    (ok (search "defun one" (call "source-outline" "path" "a.lisp")))
    ;; a write from outside this server, same second, different length
    (write-project-file root "a.lisp" "(defun one () 1) (defun two () 2)")
    (ok (search "defun two" (call "source-outline" "path" "a.lisp")))))

(deftest edit-structure-ops
  (with-project (root)
    (flet ((text () (uiop:read-file-string (merge-pathnames "s.lisp" root)))
           (op (&rest kvs) (apply #'edit "path" "s.lisp" kvs)))
      (write-project-file root "s.lisp" (format nil "(defun f () (a (b c) d))~%"))
      (op "op" "slurp" "locator" "path:0.3.1")
      (ok (search "(a (b c d))" (text)) "slurp forward")
      (op "op" "barf" "locator" "path:0.3.1")
      (ok (search "(a (b c) d)" (text)) "barf forward")
      (op "op" "transpose" "locator" "path:0.3.1")
      (ok (search "(a d (b c))" (text)) "transpose")
      (op "op" "splice" "locator" "path:0.3.2")
      (ok (search "(a d b c)" (text)) "splice")
      (op "op" "raise" "locator" "path:0.3.1")
      (ok (search "(defun f () d)" (text)) "raise")
      (ok (signals (op "op" "twist" "locator" "path:0") 'mcp:mcp-error) "op is an enum")
      (multiple-value-bind (msg error) (op "op" "wrap")
        (ok error "wrap needs a locator")
        (ok (search "locator" msg))))))

(defun file-digest (path)
  (cl-stack-pathlib:octets-hash (alexandria:read-file-into-byte-vector path)))

(deftest sha256-expected-hash
  (with-project (root)
    (let* ((path (write-project-file root "src/demo.lisp" *demo*))
           (digest (file-digest path)))
      ;; the whole-file digest of the unchanged file: the edit applies
      (multiple-value-bind (text error)
          (edit "op" "replace" "path" "src/demo.lisp" "locator" "defun caller"
                "code" "(defun caller () (frob 3))" "expected_hash" digest)
        (ok (not error) text)
        (ok (search "(frob 3)" (alexandria:read-file-into-string path))))
      ;; upper-case hex is the same digest
      (multiple-value-bind (text error)
          (edit "op" "replace" "path" "src/demo.lisp" "locator" "defun caller"
                "code" "(defun caller () (frob 4))" "dry_run" t
                "expected_hash" (concatenate 'string "sha256:" (string-upcase (subseq (file-digest path) 7))))
        (ok (not error) text))
      ;; the old digest after the file changed: a real mismatch, by its kind
      (multiple-value-bind (text error)
          (edit "op" "replace" "path" "src/demo.lisp" "locator" "defun caller"
                "code" "(defun caller () (frob 5))" "expected_hash" digest)
        (ok error)
        (ok (search (format nil "src/demo.lisp changed since it was read: its whole-file sha256 is now ~A, expected_hash was ~A."
                            (file-digest path) digest)
                    text)
            text)
        (ok (search "The form now reads (path:3)" text))
        (ok (search "(frob 3)" (alexandria:read-file-into-string path)) "nothing written"))
      ;; malformed hashes are not stale files
      (dolist (bad (list "stale" "0000" "sha256:abc" "md5:0123456789abcdef"
                         (concatenate 'string "sha256:" (make-string 64 :initial-element #\g))))
        (multiple-value-bind (text error)
            (edit "op" "delete" "path" "src/demo.lisp" "locator" "defun caller" "expected_hash" bad)
          (ok error bad)
          (ok (search (format nil "expected_hash ~S is not a file hash" bad) text) text)
          (ok (search "sha256:<64 hex>" text))
          (ok (not (search "changed since it was read" text)) bad)))
      (ok (search "defun caller" (alexandria:read-file-into-string path)) "nothing deleted")
      ;; source-read's hash still works, and so does a sha256 for move's target
      (let* ((check (call "source-check" "path" "src/demo.lisp" "rules" "none"))
             (hash (string-right-trim '(#\) #\Newline) (subseq check (+ 5 (search "hash " check))))))
        (multiple-value-bind (text error)
            (edit "op" "replace" "path" "src/demo.lisp" "locator" "defun caller"
                  "code" "(defun caller () (frob 6))" "expected_hash" hash)
          (ok (not error) text)))
      (let ((other (write-project-file root "src/other.lisp" (format nil "(in-package #:demo)~%~%(defun z () 0)~%"))))
        (multiple-value-bind (text error)
            (edit "op" "move" "path" "src/demo.lisp" "locator" "defun caller"
                  "target_path" "src/other.lisp" "target_locator" "defun z"
                  "expected_hash" (file-digest path) "target_expected_hash" (file-digest other))
          (ok (not error) text)
          (ok (search "defun caller" (alexandria:read-file-into-string other))))))))

(deftest one-bad-project-file-fails-no-other-call
  ;; #32 / #33: a project file that vanished or cannot be read is skipped
  ;; (with a note), so it does not fail a call on another file
  (with-project (root)
    (write-project-file root "src/demo.lisp" *demo*)
    (let ((bad (write-project-file root "other/bad.lisp" "(defparameter *big* 1d999)
(defun keep () :ok)
")))
      (multiple-value-bind (text error) (call "source-check" "path" "src/demo.lisp")
        (ok (not error) text)
        (ok (search "src/demo.lisp" text)))
      (ok (not (nth-value 1 (call "source-find-references" "symbol" "demo:frob"))))
      (ok (not (nth-value 1 (edit "op" "insert" "path" "src/demo.lisp" "locator" "defun frob"
                                  "code" "(defun frob2 () 2)" "dry_run" t))))
      ;; a file the server cached, then deleted: the cache entry is dropped
      (delete-file bad)
      (ok (not (nth-value 1 (call "source-check" "path" "src/demo.lisp"))))
      (ok (not (nth-value 1 (edit "op" "insert" "path" "src/demo.lisp" "locator" "defun frob"
                                  "code" "(defun frob2 () 2)" "dry_run" t)))))
    ;; a file listed but not readable is named in the note
    (unless (uiop:os-windows-p)
      (let ((locked (write-project-file root "other/locked.lisp" "(defun locked () 1)")))
        (unwind-protect
             (progn
               (uiop:run-program (list "chmod" "000" (namestring locked)))
               ;; root (CI containers) reads it anyway: nothing to test there
               (if (ignore-errors (with-open-file (in locked) (read-char in nil)) t)
                   (skip "chmod 000 does not stop this user reading (root)")
                   (multiple-value-bind (text error) (call "source-check" "path" "src/demo.lisp")
                     (ok (not error) text)
                     (ok (search "skipped 1 project file" text) text)
                     (ok (search "other/locked.lisp" text) text))))
          (uiop:run-program (list "chmod" "644" (namestring locked))))))))

;;; edit: a list of operations in one call (0.10.0)

(defparameter *three*
  (format nil "(in-package #:cl-user)~%~%(defun a () 1)~%~%(defun b () 2)~%~%(defun c () 3)~%"))

(defun project-text (root name)
  (uiop:read-file-string (merge-pathnames name root)))

(deftest batch-replaces-three-forms
  (with-project (root)
    (write-project-file root "three.lisp" *three*)
    (multiple-value-bind (text error)
        (edits "three.lisp"
               '("op" "replace" "locator" "defun a" "code" "(defun a () :one)")
               '("op" "replace" "locator" "defun b" "code" "(defun b () :two)")
               '("op" "replace" "locator" "defun c" "code" "(defun c () :three)"))
      (ok (not error) text)
      (ok (search (format nil "0 replace \"defun a\" three.lisp~%1 replace \"defun b\" three.lisp~%2 replace \"defun c\" three.lisp~%Wrote three.lisp; new file hash ") text) text)
      (ok (search "(+3 -3 lines)" text) "one line per file, not per item"))
    (ok (equal (project-text root "three.lisp")
               (format nil "(in-package #:cl-user)~%~%(defun a () :one)~%~%(defun b () :two)~%~%(defun c () :three)~%")))))

(deftest batch-items-see-earlier-items
  (with-project (root)
    (write-project-file root "three.lisp" *three*)
    (multiple-value-bind (text error)
        (edits "three.lisp"
               '("op" "insert" "locator" "defun a" "code" "(defun a2 () :new)")
               '("op" "replace" "locator" "defun a2" "code" "(defun a2 () :newer)")
               '("op" "wrap" "locator" "path:2.3" "head" "progn")
               '("op" "delete" "locator" "defun c"))
      (ok (not error) text))
    (ok (equal (project-text root "three.lisp")
               (format nil "(in-package #:cl-user)~%~%(defun a () 1)~%~%(defun a2 () (progn :newer))~%~%(defun b () 2)~%")))))

(deftest batch-across-files
  (with-project (root)
    (write-project-file root "src/demo.lisp" *demo*)
    (write-project-file root "three.lisp" *three*)
    (multiple-value-bind (text error)
        (edits "src/demo.lisp"
               '("op" "replace" "locator" "defun caller" "code" "(defun caller () (frob 3))")
               '("op" "replace" "path" "three.lisp" "locator" "defun b" "code" "(defun b () :two)")
               '("op" "move" "locator" "defun caller" "target_path" "three.lisp" "target_locator" "defun c")
               '("op" "add-export" "package" "demo" "symbol" "caller"))
      (ok (not error) text)
      (ok (search "Wrote src/demo.lisp" text))
      (ok (search "Wrote three.lisp" text)))
    (ok (search "(:export #:frob #:caller)" (project-text root "src/demo.lisp")))
    (ok (not (search "defun caller" (project-text root "src/demo.lisp"))))
    (ok (search (format nil "(defun b () :two)~%~%(defun c () 3)~%~%(defun caller () (frob 3))")
                (project-text root "three.lisp")))))

(deftest batch-failure-writes-nothing
  (with-project (root)
    (write-project-file root "src/demo.lisp" *demo*)
    (write-project-file root "three.lisp" *three*)
    (multiple-value-bind (text error)
        (edits "three.lisp"
               '("op" "replace" "locator" "defun a" "code" "(defun a () :one)")
               '("op" "replace" "path" "src/demo.lisp" "locator" "defun caller" "code" "(defun caller () 0)")
               '("op" "replace" "locator" "defun nope" "code" "(defun nope ())")
               '("op" "delete" "locator" "defun b"))
      (ok error)
      (ok (search "edits[2] replace \"defun nope\": No form matches" text) text)
      (ok (search "(defun a ___)  path:1" text) "the usual retry information"))
    (ok (equal (project-text root "three.lisp") *three*))
    (ok (equal (project-text root "src/demo.lisp") *demo*))
    (multiple-value-bind (text error)
        (edits "three.lisp"
               '("op" "replace" "locator" "defun a" "code" "(defun a () :one)")
               '("op" "replace" "locator" "defun b" "code" "(defun b () (oops)"))
      (ok error)
      (ok (search "edits[1]" text) text)
      (ok (search "balanced" text) text))
    (ok (equal (project-text root "three.lisp") *three*))
    (ok (signals (edits "three.lisp" '("op" "twist" "locator" "defun a")) 'mcp:mcp-error) "op is an enum")
    (multiple-value-bind (text error) (call "edit" "path" "three.lisp" "edits" #())
      (ok error)
      (ok (search "list of {\"op\"" text) text))))

(deftest batch-stale-hash
  (with-project (root)
    (write-project-file root "three.lisp" *three*)
    (let ((hash (lisp-source-protocol:text-hash *three*)))
      ;; checked once per file, against the file before the call: a later
      ;; item's hash is still the file's hash on disk
      (multiple-value-bind (text error)
          (edits "three.lisp"
                 (list "op" "replace" "locator" "defun a" "code" "(defun a () :one)" "expected_hash" hash)
                 (list "op" "replace" "locator" "defun b" "code" "(defun b () :two)" "expected_hash" hash))
        (ok (not error) text))
      ;; now stale: the retry info comes back, nothing is written
      (multiple-value-bind (text error)
          (edits "three.lisp"
                 '("op" "replace" "locator" "defun c" "code" "(defun c () :three)")
                 (list "op" "replace" "locator" "defun a" "code" "(defun a () 1)" "expected_hash" hash))
        (ok error)
        (ok (search "edits[1] replace \"defun a\"" text) text)
        (ok (search "changed since it was read" text) text)
        (ok (search "The form now reads (path:1)" text) text)
        (ok (search (format nil "retry with expected_hash ~A"
                            (lisp-source-protocol:text-hash (project-text root "three.lisp")))
                    text)
            text)
        (ok (search "Nothing was written." text)))
      (ok (search "(defun c () 3)" (project-text root "three.lisp"))))))

(deftest batch-dry-run-shows-one-diff-per-file
  (with-project (root)
    (write-project-file root "three.lisp" *three*)
    (let ((text (edits "three.lisp" :dry-run t
                       '("op" "replace" "locator" "defun a" "code" "(defun a () :one)")
                       '("op" "replace" "locator" "defun c" "code" "(defun c () :three)")
                       '("op" "new-file" "path" "fresh.lisp" "code" "(defun fresh () t)"))))
      (ok (search "Dry run, nothing written to three.lisp" text) text)
      (ok (not (search "--- a/three.lisp" text :start2 (1+ (search "--- a/three.lisp" text)))) "one combined diff")
      (ok (search "+(defun a () :one)" text))
      (ok (search "+(defun c () :three)" text))
      (ok (search "Dry run, nothing written to fresh.lisp (new)" text))
      (ok (search "+(defun fresh () t)" text)))
    (ok (equal (project-text root "three.lisp") *three*))
    (ok (not (probe-file (merge-pathnames "fresh.lisp" root))))))

(deftest batch-structure-ops
  (with-project (root)
    (write-project-file root "s.lisp" (format nil "(defun f () (a (b c) d))~%~%(defun g (x) (list x))~%"))
    (multiple-value-bind (text error)
        (edits "s.lisp"
               '("op" "slurp" "locator" "path:0.3.1")
               '("op" "splice" "locator" "path:0.3.1")
               '("op" "transpose" "locator" "path:0.3.1")
               '("op" "wrap" "locator" "path:1.3" "head" "when x")
               '("op" "raise" "locator" "path:1.3.2")
               '("op" "rename-symbol" "symbol" "cl-user::g" "new_name" "gee"))
      (ok (not error) text)
      (ok (search "5 rename-symbol cl-user::g → gee: 1 file" text) text))
    (ok (equal (project-text root "s.lisp")
               (format nil "(defun f () (a c b d))~%~%(defun gee (x) (list x))~%")))))

(deftest batch-new-files
  (with-project (root)
    (multiple-value-bind (text error)
        (edits "src/one.lisp"
               '("op" "new-file" "code" "(in-package #:cl-user)")
               (list "op" "new-file" "path" "src/two.lisp" "code" (format nil "(in-package #:cl-user)~%~%(defun two () 2)"))
               '("op" "insert" "locator" "path:0" "code" "(defun one () 1)")
               '("op" "replace" "path" "src/two.lisp" "locator" "defun two" "code" "(defun two () (one))"))
      (ok (not error) text)
      (ok (search "Wrote src/one.lisp (new)" text)))
    (ok (equal (project-text root "src/one.lisp") (format nil "(in-package #:cl-user)~%~%(defun one () 1)~%")))
    (ok (equal (project-text root "src/two.lisp") (format nil "(in-package #:cl-user)~%~%(defun two () (one))~%")))
    (multiple-value-bind (text error)
        (edits "src/three.lisp"
               '("op" "new-file" "code" "(x)")
               '("op" "new-file" "path" "src/one.lisp" "code" "(y)"))
      (ok error)
      (ok (search "edits[1]" text))
      (ok (search "exists; edit it instead" text)))
    (ok (not (probe-file (merge-pathnames "src/three.lisp" root))) "nothing created")))

(defun big-file-text (forms)
  "About 4 lines per form: FORMS defuns, each with a docstring and a LET."
  (with-output-to-string (s)
    (format s "(in-package #:cl-user)~%")
    (dotimes (i forms)
      (format s "~%(defun big-~D (x)~%  \"Form ~D.\"~%  (let ((y (* x ~D)))~%    (+ x y)))~%" i i i))))

(deftest batch-on-a-big-file
  (with-project (root)
    (write-project-file root "big.lisp" (big-file-text 2400))
    (let* ((start (get-internal-real-time))
           (text (edits "big.lisp"
                        '("op" "replace" "locator" "defun big-10" "code" "(defun big-10 (x) :ten)")
                        '("op" "replace" "locator" "defun big-1200" "code" "(defun big-1200 (x) :mid)")
                        '("op" "replace" "locator" "defun big-2390" "code" "(defun big-2390 (x) :end)")))
           (ms (round (* 1000 (- (get-internal-real-time) start)) internal-time-units-per-second)))
      (ok (search "Wrote big.lisp" text) text)
      (ok (search "(+3 -12 lines)" text) text)
      (ok (< ms 30000) (format nil "3 replaces on a ~D-line file in ~D ms"
                               (count #\Newline (project-text root "big.lisp")) ms))
      (ok (search "(defun big-1200 (x) :mid)" (project-text root "big.lisp"))))))

(deftest file-vanishes-between-listing-and-reading
  ;; #32 (1): the listing still names a file another process just deleted
  (with-project (root)
    (let* ((demo (write-project-file root "src/demo.lisp" *demo*))
           (gone (merge-pathnames "other/gone.lisp" root))
           (real (fdefinition 'lisp-mcp::project-files)))
      (unwind-protect
           (progn
             (setf (fdefinition 'lisp-mcp::project-files)
                   (lambda (&rest args) (declare (ignore args)) (list demo gone)))
             (multiple-value-bind (sources skipped) (lisp-mcp::project-sources)
               (ok (= 1 (length sources)))
               (ok (= 1 (length skipped)))
               (ok (search "gone.lisp" (car (first skipped))))
               (ok (equal "deleted" (cdr (first skipped)))))
             (multiple-value-bind (text error) (call "source-check" "path" "src/demo.lisp")
               (ok (not error) text)
               (ok (search "gone.lisp: deleted" text) text)))
        (setf (fdefinition 'lisp-mcp::project-files) real)))))

(deftest edit-refuses-unknown-item-keys
  ;; #98: dry_run inside an item was ignored, and the edit written
  (with-project (root)
    (let ((path (write-project-file root "src/demo.lisp" *demo*)))
      (multiple-value-bind (text error)
          (edits "src/demo.lisp" '("op" "delete" "locator" "defun caller")
                 '("op" "delete" "locator" "defun frob" "dry_run" t))
        (ok error "a tool error")
        (ok (search "edits[1]: dry_run belongs to the edit call" text) text)
        (ok (search "Nothing was written" text)))
      (multiple-value-bind (text error)
          (edits "src/demo.lisp" '("op" "delete" "locator" "defun caller" "lcoator" "x"))
        (ok error "a tool error")
        (ok (search "edits[0]: unknown key lcoator. An item takes " text) text))
      (ok (equal *demo* (alexandria:read-file-into-string path)) "the file is unchanged")
      (multiple-value-bind (text error)
          (edits "src/demo.lisp" '("op" "delete" "locator" "defun caller" "expectedHash" ""))
        (ok (not error) (format nil "another spelling of an item key is taken: ~A" text))))))

(deftest edit-refuses-keys-of-other-ops
  ;; #158: each op checks its own keys, before anything is read or written
  (with-project (root)
    (let ((path (write-project-file root "src/demo.lisp" *demo*)))
      (multiple-value-bind (text error)
          (edits "src/demo.lisp" '("op" "delete" "locator" "defun caller")
                 '("op" "delete" "locator" "defun frob" "head" "x"))
        (ok error "a tool error")
        (ok (search "edits[1]" text) text)
        (ok (search "head belongs to wrap, not delete" text) text)
        (ok (search "Nothing was written" text) text))
      (multiple-value-bind (text error)
          (edits "src/demo.lisp" '("op" "repair" "code" "x"))
        (ok error "a tool error")
        (ok (search "code belongs to replace, insert, new-file, not repair" text) text))
      (multiple-value-bind (text error)
          (edits "src/demo.lisp" '("op" "rename-symbol" "symbol" "cl-user::frob" "new_name" "f"
                                   "targetPath" "x"))
        (ok error "a tool error")
        (ok (search "targetPath belongs to move, not rename-symbol" text) text))
      (ok (equal *demo* (alexandria:read-file-into-string path)) "the file is unchanged"))))

(deftest edit-schema-from-op-registry
  ;; #158: the op enum and the per-key notes come from the op definitions
  (let ((props (gethash "properties" lisp-mcp::+edit-item+)))
    (ok (equal (coerce (gethash "enum" (gethash "op" props)) 'list)
               (mapcar #'lisp-mcp::edit-op-name lisp-mcp::*edit-op-registry*)))
    (ok (equal (gethash "description" (gethash "head" props)) "wrap"))
    (ok (equal (gethash "description" (gethash "target_path" props)) "move"))
    (ok (equal (gethash "description" (gethash "index" props)) "repair: imbalance"))))
