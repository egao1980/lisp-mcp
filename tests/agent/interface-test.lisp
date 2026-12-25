(in-package #:lisp-mcp/agent/tests)

;;; #153: lisp-mcp/agent is another system: it uses only what lisp-mcp exports.

(defparameter *catalog-interface*
  '(;; tool catalog
    (:function "TOOL-CATALOG") (:function "FIND-TOOL") (:function "TOOL-DEF-NAME")
    (:function "TOOL-DEF-DESCRIPTION") (:function "TOOL-DEF-SCHEMA") (:function "TOOL-DEF-GROUP")
    (:function "TOOL-DEF-ANNOTATIONS") (:function "TOOL-SCHEMA") (:function "SERVED-HANDLER")
    (:function "VISIBLE-TOOL-NAMES") (:function "IMAGE-TOOLS-P") (:function "GROUP-ON-P")
    (:function "SERVER-INSTRUCTIONS") (:variable "*SERVER*")
    ;; state
    (:function "MAKE-STATE") (:function "CLOSE-STATE") (:function "STATE-LOCK") (:function "STATE-JOBS")
    (:function "STATE-TOOL-GROUPS") (:function "STATE-ENTRIES") (:function "STATE-DEFAULT-CONNECTION")
    (:function "STATE-CONNECTION-HOOK") (:function "STATE-JOB-HOOK")
    ;; connections
    (:function "FIND-CONNECTION") (:function "CONNECTION-NAMED") (:function "ENTRY-NAME")
    (:function "ENTRY-CONNECTION") (:function "REGISTERED-NAME") (:function "CONNECTION-LANGUAGE")
    (:function "NOTE-CONNECTION-LANGUAGE") (:function "LISP-CONNECTION-P")
    (:function "DISCONNECT-CONNECTION") (:function "REMOVE-CONNECTION") (:function "PROCESS-STOPPED-P")
    ;; jobs
    (:function "JOB-ID") (:function "JOB-STATE") (:function "JOB-SUMMARY") (:function "JOB-END-PHRASE")
    (:function "JOB-SECONDS") (:function "JOB-RESULT") (:function "JOB-CONNECTION")
    (:function "JOB-CONNECTION-OF") (:function "JOB-RUNNING-P") (:function "JOB-INTERRUPT-THREAD")
    ;; arguments, conditions
    (:function "ARG") (:function "ARG-STRING") (:function "ARG-INT") (:function "ARG-BOOL")
    (:function "BAD-ARGUMENT") (:condition "LISP-MCP-ERROR")
    ;; source and debugger text
    (:function "READ-PROJECT-FILE") (:function "LOCATE-IN") (:function "RENDER-DEBUGGER")
    (:variable "*VERBOSE*") (:variable "*TERSE-FRAMES*") (:variable "*TOOL-GROUPS*") (:variable "*BACKENDS*") (:function "CONNECTIONS-SNAPSHOT"))
  "#153: what lisp-mcp exports for lisp-mcp/agent (and any other in-process user).")

(deftest lisp-mcp-exports-the-catalog-interface
  (dolist (entry *catalog-interface*)
    (destructuring-bind (kind name) entry
      (multiple-value-bind (symbol status) (find-symbol name "LISP-MCP")
        (ok (eq status :external) (format nil "lisp-mcp exports ~A" name))
        (ok (ecase kind
              (:function (fboundp symbol))
              (:variable (boundp symbol))
              (:condition (and (find-class symbol nil) (subtypep symbol 'condition))))
            (format nil "~A is a ~(~A~)" name kind))))))

(deftest agent-reads-no-lisp-mcp-internal
  ;; the agent's source names no lisp-mcp symbol that is not external
  (let ((lm (find-package "LISP-MCP"))
        (internal '())
        (directory (merge-pathnames "src/agent/" (asdf:system-source-directory "lisp-mcp"))))
    (dolist (file (directory (merge-pathnames "*.lisp" directory)))
      (with-open-file (in file)
        (let ((*package* (find-package "LISP-MCP/AGENT"))
              (*read-eval* nil))
          (loop for form = (read in nil in)
                until (eq form in)
                do (labels ((walk (x)
                              (cond ((symbolp x)
                                     (when (and (eq (symbol-package x) lm)
                                                (not (eq :external (nth-value 1 (find-symbol (symbol-name x) lm)))))
                                       (pushnew (format nil "~A: ~(~A~)" (pathname-name file) (symbol-name x))
                                                internal :test #'string=)))
                                    ((consp x) (walk (car x)) (walk (cdr x))))))
                     (walk form))))))
    (ok (null internal) (format nil "lisp-mcp internals read: ~{~A~^, ~}" (sort internal #'string<)))))

(defparameter *tested-packages*
  '("lisp-mcp" "lisp-mcp/agent" "repl-protocol" "repl" "ai-agent-protocol" "a"
    "llm-protocol" "llm" "json-protocol" "json" "mcp-protocol" "process-protocol")
  "#184: packages (and the tests' nicknames for them) of the systems these tests use.")

(defun double-colon-uses (text)
  "The PACKAGE:: prefixes of *TESTED-PACKAGES* in TEXT, each once."
  (let ((found '()))
    (dolist (name *tested-packages* (nreverse found))
      (let ((needle (format nil "~A::" name)))
        (loop for start = (search needle text :test #'char-equal)
                then (search needle text :test #'char-equal :start2 (1+ start))
              while start
              when (or (zerop start)
                       (not (let ((c (char text (1- start))))
                              (or (alphanumericp c) (find c "-/.*+%_~")))))
                do (pushnew needle found :test #'string=)
                   (return))))))

(deftest agent-tests-read-only-exports
  ;; #184: these tests are another system too: no PACKAGE:: of what they test
  (let ((uses '())
        (directory (merge-pathnames "tests/agent/" (asdf:system-source-directory "lisp-mcp"))))
    (dolist (file (directory (merge-pathnames "*.lisp" directory)))
      (dolist (use (double-colon-uses (uiop:read-file-string file)))
        (push (format nil "~A: ~(~A~)" (pathname-name file) use) uses)))
    (ok (null uses) (format nil "internals read: ~{~A~^, ~}" (sort uses #'string<))))
  (ok (eq :external (nth-value 1 (find-symbol "LISP-TOOLS-STATE" "LISP-MCP/AGENT")))
      "lisp-mcp/agent exports lisp-tools-state")
  (ok (null (double-colon-uses "(x:: lisp-mcp-probe::answer my-app::y)")) "other packages pass")
  (ok (equal (list (format nil "~A::" "repl"))
             (double-colon-uses (format nil "(~A::find-program x)" "repl"))) "a nickname counts"))

(deftest close-state-is-idempotent-and-drops-the-hooks
  ;; #153: CLOSE-STATE interrupts running jobs, disconnects every connection
  ;; (killing spawned images) and clears the hooks; twice is fine; → NIL
  (let* ((make (find-symbol "MAKE-STATE" "LISP-MCP"))
         (close (find-symbol "CLOSE-STATE" "LISP-MCP"))
         (hook (find-symbol "STATE-CONNECTION-HOOK" "LISP-MCP"))
         (state (funcall make :root (uiop:temporary-directory))))
    (funcall (fdefinition (list 'setf hook)) (lambda (&rest args) (declare (ignore args))) state)
    (ok (fboundp close) "lisp-mcp has CLOSE-STATE")
    (when (fboundp close)
      (ok (null (funcall close state)))
      (ok (null (funcall hook state)) "the connection hook is gone")
      (ok (null (funcall close state)) "a second close is fine"))))
