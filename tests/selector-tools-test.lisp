(in-package #:lisp-mcp/tests)

;;; 0.11.0: selector locators, where first / last, selectors in results

(defparameter *selected*
  "(in-package #:cl-user)

(defmacro with-thing ((var) &body body) `(let ((,var 1)) ,@body))

(defun foo (a)
  \"Doc.\"
  (let ((x 1))
    (setf a x)
    (setf a 2))
  a)

(with-upgradability ()
  (defun upgrade-asdf () 1))

(with-thing (z)
  (print z))

(defun dup ()
  (log 1)
  (log 2)
  (log 3))
")

(deftest selector-read
  (with-project (root)
    (write-project-file root "s.lisp" *selected*)
    (flet ((read-form (locator) (call "source-read" "path" "s.lisp" "locator" locator)))
      (ok (search "(setf a 2)" (read-form "defun foo//setf[2]")))
      (ok (search "(setf a 2)" (read-form "defun foo//setf[last]")))
      (ok (search "(defun upgrade-asdf () 1)" (read-form "//defun upgrade-asdf")) "#27")
      (ok (search "(defun upgrade-asdf () 1)" (read-form "defun upgrade-asdf")) "#27, old locator")
      (ok (search "(print z)" (read-form "with-thing/@body[1]")) "a project &body macro")
      (ok (search "(log 2)" (read-form "defun dup/log~L20")))
      (ok (search "(setf a 2)" (read-form "\"defun foo//setf[2]\"  path:3.4.3")) "a copied result line"))))

(deftest selector-misses-and-ambiguity
  (with-project (root)
    (write-project-file root "s.lisp" *selected*)
    (multiple-value-bind (text error) (call "source-read" "path" "s.lisp" "locator" "defun foo//setq")
      (ok error)
      (ok (search "Step 2 (//setq) found nothing" text) text)
      (ok (search "\"defun foo//setf[1]\"  path:" text) text))
    (multiple-value-bind (text error) (call "source-read" "path" "s.lisp" "locator" "defun dup/log")
      (ok error)
      (ok (search "add [n] or ~L<line>" text) text)
      (ok (search "\"defun dup/log[3]\"  path:" text) text))
    (multiple-value-bind (text error) (call "source-read" "path" "s.lisp" "locator" "defun foo/@nope")
      (ok error)
      (ok (search "unknown role" text) text))))

(deftest selector-edits
  (with-project (root)
    (write-project-file root "s.lisp" *selected*)
    (multiple-value-bind (text error)
        (edits "s.lisp"
               '("op" "replace" "locator" "defun foo//let" "code" "(let ((x 3)) (setf a x))")
               '("op" "insert" "locator" "defun foo/@body" "where" "last" "code" "(print a)")
               '("op" "insert" "locator" "defun foo/@body" "where" "first" "code" "(check-type a integer)")
               '("op" "insert" "locator" "defun dup" "where" "last" "code" "(log 4)")
               '("op" "replace" "locator" "line:13:2" "code" "(defun upgrade-asdf () 2)"))
      (ok (not error) text)
      (ok (search "4 replace \"line:13:2\" s.lisp = \"defun upgrade-asdf\"" text) text)
      (let ((new (project-text root "s.lisp")))
        (ok (search (format nil "  \"Doc.\"~%  (check-type a integer)~%  (let ((x 3)) (setf a x))~%  a~%  (print a))") new) new)
        (ok (search (format nil "  (log 3)~%  (log 4))") new) new)
        (ok (search "(defun upgrade-asdf () 2)" new) new)))))

(deftest selector-move-first
  (with-project (root)
    (write-project-file root "s.lisp" *selected*)
    (multiple-value-bind (text error)
        (edit "op" "move" "path" "s.lisp" "locator" "defun dup/log[3]"
              "target_locator" "defun dup/@body" "where" "first")
      (ok (not error) text))
    (ok (search (format nil "(defun dup ()~%  (log 3)~%  (log 1)~%  (log 2))") (project-text root "s.lisp"))
        (project-text root "s.lisp"))))

(deftest selectors-in-results
  (with-project (root)
    (write-project-file root "s.lisp" *selected*)
    (let ((refs (call "source-find-references" "symbol" "cl:log")))
      (ok (search "\"defun dup/log[2]\"" refs) refs))
    (ok (search "\"defun dup/log[1]\"" (call "source-find-references" "symbol" "log" "package" "cl")))))

(deftest old-names-with-a-slash
  (ok (equal (lisp-mcp:parse-locator "defun a/b")
             (list :either '(:definition "defun" "a/b") (lisp-source-protocol:parse-selector "defun a/b"))))
  (with-project (root)
    (write-project-file root "slash.lisp" (format nil "(defun a/b () 1)~%(defun a () (b))~%"))
    (ok (search "(defun a/b () 1)" (call "source-read" "path" "slash.lisp" "locator" "defun a/b")))
    (ok (search "(b)" (call "source-read" "path" "slash.lisp" "locator" "defun a/b[1]")))))

(deftest outline-descends-into-project-macros
  ;; #27: a project &body macro wrapping definitions
  (with-project (root)
    (write-project-file root "m.lisp" (format nil "(defmacro in-section (name &body body) (declare (ignore name)) `(progn ,@body))~%~%(in-section \"x\"~%  (defun s1 () 1)~%  (defun s2 () 2))~%"))
    (let ((outline (call "source-outline" "path" "m.lisp")))
      (ok (search "defun s2 ()" outline) outline))
    (ok (search "(defun s2 () 2)" (call "source-read" "path" "m.lisp" "locator" "defun s2")))
    (ok (search "(defun s1 () 1)" (call "source-read" "path" "m.lisp" "locator" "in-section/@body[1]")))))
