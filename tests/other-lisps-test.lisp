(in-package #:lisp-mcp/tests)

;;; #87, #94: forms this server builds for an image print their strings in wire
;;; syntax. SBCL prints a base-string readably as #A((n) BASE-CHAR . "…"),
;;; which ECL read as a list ("CAR of a string"); CCL and ABCL cannot read it.
;;; Run against each of those Lisps Roswell has installed; skipped otherwise.

(defparameter *other-lisps* '("ecl" "ccl-bin" "abcl-bin")
  "Roswell implementation names the #94 test spawns an image of.")

(defun installed-ros-lisp (implementation)
  "The newest IMPLEMENTATION/version Roswell has installed (listed last), or NIL
(no ros, none installed)."
  (when (nth-value 1 (repl-protocol:find-program "ros"))
    (let ((out (ignore-errors
                 (uiop:run-program (list "ros" "list" "installed" implementation)
                                   :output :string :error-output nil :ignore-error-status t))))
      (car (last (loop for line in (and out (uiop:split-string out :separator '(#\Newline)))
                       for name = (string-trim " " line)
                       when (alexandria:starts-with-subseq (concatenate 'string implementation "/") name)
                         collect name))))))

(deftest run-tests-on-other-lisps-with-a-base-string-name
  (dolist (implementation *other-lisps*)
    (let ((lisp (installed-ros-lisp implementation)))
      (if (null lisp)
          (skip (format nil "~A: not installed with Roswell" implementation))
          (with-project (root)
            (let ((asd (write-project-file
                        root "demo94.asd"
                        "(defsystem \"demo94\" :perform (test-op (o c) (format t \"~&demo94 tested on ~A~%\" (lisp-implementation-type))))")))
              (multiple-value-bind (text error)
                  (rcall lisp "repl-spawn" "command" (format nil "ros -L ~A +Q run --" lisp))
                (ok (not error) (format nil "~A spawned: ~A" lisp (head-lines text 1))))
              (unwind-protect
                   (let ((name (coerce "demo94" 'base-string))
                         ;; as on a request or job thread before #90: print readably
                         (*print-readably* t))
                     (ok (not (nth-value 1 (rcall lisp "repl-eval" "code"
                                                  (format nil "(asdf:load-asd ~A)"
                                                          (repl-protocol:wire-form-string (namestring asd)))))))
                     (multiple-value-bind (text error) (rcall lisp "repl-load-system" "system" name "timeout" 600)
                       (ok (and (not error) (search "=> T" text)) (format nil "~A: repl-load-system" lisp)))
                     (multiple-value-bind (text error) (rcall lisp "repl-run-tests" "system" name "timeout" 600)
                       (ok (and (not error) (search "demo94 tested on" text)) (format nil "~A: repl-run-tests" lisp))))
                (rcall lisp "repl-disconnect"))))))))

(deftest compile-a-form-on-other-lisps
  ;; #185: ABCL refused the file's name as the name of a buffer
  (dolist (implementation *other-lisps*)
    (let ((lisp (installed-ros-lisp implementation)))
      (if (null lisp)
          (skip (format nil "~A: not installed with Roswell" implementation))
          (with-project (root)
            (write-project-file root "demo185.lisp"
                                "(in-package #:cl-user)

(defun demo185 (x) (* 2 x))

(defun demo185-warns () (demo185-undefined 1))
")
            (flet ((compiles (what &rest arguments)
                     (multiple-value-bind (text error)
                         (apply #'rcall lisp "repl-compile" "path" "demo185.lisp" arguments)
                       (ok (and (not error) (search " ok (" text))
                           (format nil "~A, ~A: ~A" lisp what (head-lines text 1))))))
              (multiple-value-bind (text error)
                  (rcall lisp "repl-spawn" "command" (format nil "ros -L ~A +Q run --" lisp))
                (ok (not error) (format nil "~A spawned: ~A" lisp (head-lines text 1))))
              (unwind-protect
                   (progn
                     (compiles "a form" "locator" "defun demo185")
                     (ok (search "=> 42" (rcall lisp "repl-eval" "code" "(cl-user::demo185 21)"))
                         (format nil "~A: it is defined" lisp))
                     (compiles "a form with a warning" "locator" "defun demo185-warns")
                     (compiles "the file"))
                (rcall lisp "repl-disconnect"))))))))
