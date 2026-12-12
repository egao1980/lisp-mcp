(in-package #:lisp-mcp/tests)

;;; 0.11.0: pattern locators, string selectors, where first / last, patterns in results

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

(deftest pattern-read
  (with-project (root)
    (write-project-file root "s.lisp" *selected*)
    (flet ((read-form (locator) (call "source-read" "path" "s.lisp" "locator" locator)))
      (ok (search "(setf a 2)" (read-form "(:in \"defun foo\" (:nth 2 (setf ___)))")))
      (ok (search "(setf a 2)" (read-form "(:in (defun foo ___) (:nth -1 (setf ___)))")))
      (ok (search "(setf a 2)" (read-form "(defun foo ___ (:deep (:target (setf _ 2))))")))
      (ok (search "(setf a 2)" (read-form "defun foo//(setf _ 2)")) "a pattern step in a string selector")
      (ok (search "(defun upgrade-asdf () 1)" (read-form "//defun upgrade-asdf")) "#27")
      (ok (search "(defun upgrade-asdf () 1)" (read-form "defun upgrade-asdf")) "#27, old locator")
      (ok (search "(print z)" (read-form "(with-thing (:args) (:target (:body)))")) "a project &body macro")
      (ok (search "(log 2)" (read-form "(:near 20 (log _))")))
      (ok (search "(setf a 2)" (read-form "(setf a 2)  path:2.4.3")) "a copied result line"))))

(deftest pattern-misses-and-ambiguity
  (with-project (root)
    (write-project-file root "s.lisp" *selected*)
    (flet ((miss (locator)
             (multiple-value-bind (text error) (call "source-read" "path" "s.lisp" "locator" locator)
               (ok error locator)
               text)))
      (let ((text (miss "(defun foo ___ (:deep (setq ___)))")))
        (ok (search "Matched `(defun foo ___` but no `(setq ___)` inside it" text) text)
        (ok (search "(defun foo ___)  path:2, line 5" text) text))
      (let ((text (miss "(:in \"defun nope\" (log _))")))
        (ok (search "Its context \"defun nope\" finds nothing" text) text))
      (let ((text (miss "defun foo//setq")))
        (ok (search "Step 2 (//setq) found nothing" text) text)
        (ok (search "(setf a x)  path:" text) text))
      (let ((text (miss "defun dup/log")))
        (ok (search "pick one with (:nth N …) or (:near LINE …)" text) text)
        (ok (search "(log 2)  path:5.4" text) text))
      (ok (search "unknown role" (miss "defun foo/@nope")))
      (ok (search "a pattern is one form" (miss "(log _) [2]")))
      (ok (search "No form matches" (miss "(log #.(error \"boom\"))")) "#. is never evaluated"))))

(deftest pattern-edits
  (with-project (root)
    (write-project-file root "s.lisp" *selected*)
    (multiple-value-bind (text error)
        (edits "s.lisp"
               '("op" "replace" "locator" "line:13:2" "code" "(defun upgrade-asdf () 2)")
               '("op" "replace" "locator" "(defun foo ___ (:deep (:target (let ___))))" "code" "(let ((x 3)) (setf a x))")
               '("op" "insert" "locator" "(defun foo (:args) (:target (:body)))" "where" "last" "code" "(print a)")
               '("op" "insert" "locator" "defun foo/@body" "where" "first" "code" "(check-type a integer)")
               '("op" "insert" "locator" "(defun dup ___)" "where" "last" "code" "(log 4)"))
      (ok (not error) text)
      (ok (search "0 replace \"line:13:2\" s.lisp = (defun upgrade-asdf ___)" text) text)
      (let ((new (project-text root "s.lisp")))
        (ok (search (format nil "  \"Doc.\"~%  (check-type a integer)~%  (let ((x 3)) (setf a x))~%  a~%  (print a))") new) new)
        (ok (search (format nil "  (log 3)~%  (log 4))") new) new)
        (ok (search "(defun upgrade-asdf () 2)" new) new)))))

(deftest pattern-move-first
  (with-project (root)
    (write-project-file root "s.lisp" *selected*)
    (multiple-value-bind (text error)
        (edit "op" "move" "path" "s.lisp" "locator" "(:in \"defun dup\" (:nth -1 (log _)))"
              "target_locator" "(defun dup _ (:target (:body)))" "where" "first")
      (ok (not error) text))
    (ok (search (format nil "(defun dup ()~%  (log 3)~%  (log 1)~%  (log 2))") (project-text root "s.lisp"))
        (project-text root "s.lisp"))))

(deftest documented-locator-forms
  ;; #77: each locator form the server instructions list, through the tools
  (with-project (root)
    (write-project-file root "s.lisp" *selected*)
    (flet ((read-form (locator) (call "source-read" "path" "s.lisp" "locator" locator))
           (miss (locator)
             (multiple-value-bind (text error) (call "source-read" "path" "s.lisp" "locator" locator)
               (ok error locator)
               text)))
      (ok (search "(let ((x 1))" (read-form "(defun foo ___ (:target (let ___)) _)")) "(:target P)")
      (ok (search "(setf a x)" (read-form "(defun foo ___ (:deep (:target (setf a x))))")) "(:deep P)")
      (ok (search "(a)" (read-form "(defun foo (:target (:args)) ___)")) "(:args)")
      (ok (search "\"Doc.\"" (read-form "(defun foo _ (:target (:doc)) ___)")) "(:doc)")
      (ok (search "(log 1)" (read-form "(defun dup _ (:body (:target _) ___))")) "(:body)")
      (ok (search "(setf a 2)" (read-form "(:in (defun foo ___) (setf a 2))")) "(:in C P), pattern C")
      (ok (search "(setf a 2)" (read-form "(:in \"defun foo\" (setf a 2))")) "(:in C P), string C")
      (ok (search "(setf a 2)" (read-form "(:in (defun foo ___) (:in (let ___) (setf a 2)))")) "nested (:in …)")
      (ok (search "(log 2)" (read-form "(:near 20 (log _))")) "(:near LINE P)")
      (ok (search "(log 3)" (read-form "(:nth 3 (log _))")) "(:nth N P)")
      (ok (search "(log 2)" (read-form "(:nth 2 (:in (defun dup ___) (log _)))")) "(:nth N (:in C P))")
      (let ((text (miss "(:in (defun foo ___) (setq ___))")))
        (ok (search "No form matches" text) text)
        (ok (not (search "ECASE" text)) text))
      (let ((text (miss "(:in (defun foo ___) (:body _ (:target (setq ___))))")))
        (ok (search "No form matches" text) text)
        (ok (not (search "ECASE" text)) text)))
    (multiple-value-bind (text error)
        (edits "s.lisp"
               '("op" "replace" "locator" "(:in (defun foo ___) (setf a 2))" "code" "(setf a 3)")
               '("op" "wrap" "locator" "(:in \"defun dup\" (log 1))" "head" "progn")
               '("op" "move" "locator" "(:in (defun dup ___) (log 3))"
                 "target_locator" "(:in (defun dup ___) (:nth 1 (progn ___)))" "where" "before"))
      (ok (not error) text)
      (let ((new (project-text root "s.lisp")))
        (ok (search "(setf a 3)" new) new)
        (ok (search (format nil "(defun dup ()~%  (log 3)~%  (progn (log 1))~%  (log 2))") new) new)))
    (multiple-value-bind (text error)
        (edit "op" "move" "path" "s.lisp" "locator" "(:in (defun dup ___) (log 2))"
              "target_locator" "(:in (defun dup ___) (:body _ (:target (zzz ___))))" "where" "before")
      (ok error text)
      (ok (search "No form matches" text) text)
      (ok (not (search "ECASE" text)) text))))

(deftest patterns-in-results
  (with-project (root)
    (write-project-file root "p.lisp" (format nil "(defun g ()~%  (print 1)~%  (print 1))~%"))
    (let* ((refs (call "source-find-references" "symbol" "cl:print"))
           (patterns (loop for line in (rest (uiop:split-string (string-right-trim '(#\Newline) refs) :separator '(#\Newline)))
                           collect (subseq line (+ 2 (search "  (" line))))))
      (ok (search "(:nth 1 (print 1))" refs) refs)
      (ok (= 2 (length patterns)) refs)
      ;; each printed pattern reads back to its own line
      (loop for pattern in patterns
            for line from 2
            do (ok (search (format nil "lines ~D-~D" line line)
                           (call "source-read" "path" "p.lisp" "locator" pattern))
                   pattern)))))

(deftest old-names-with-a-slash
  (ok (equal (lisp-mcp:parse-locator "defun a/b")
             (list :either '(:definition "defun" "a/b") (lisp-source-protocol:parse-selector "defun a/b"))))
  (with-project (root)
    (write-project-file root "slash.lisp" (format nil "(defun a/b () 1)~%(defun a () (b))~%"))
    (ok (search "(defun a/b () 1)" (call "source-read" "path" "slash.lisp" "locator" "defun a/b")))
    (ok (search "(b)" (call "source-read" "path" "slash.lisp" "locator" "defun a//b")))))

(deftest outline-descends-into-project-macros
  ;; #27: a project &body macro wrapping definitions
  (with-project (root)
    (write-project-file root "m.lisp" (format nil "(defmacro in-section (name &body body) (declare (ignore name)) `(progn ,@body))~%~%(in-section \"x\"~%  (defun s1 () 1)~%  (defun s2 () 2))~%"))
    (let ((outline (call "source-outline" "path" "m.lisp")))
      (ok (search "defun s2 ()" outline) outline))
    (ok (search "(defun s2 () 2)" (call "source-read" "path" "m.lisp" "locator" "defun s2")))
    (ok (search "(defun s1 () 1)" (call "source-read" "path" "m.lisp" "locator" "(in-section _ (:body (:target _) ___))")))))
