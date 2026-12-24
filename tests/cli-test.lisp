(in-package lisp-mcp/tests)

;;; #157: the command line through cli-protocol

(defun call-with-environment (bindings function)
  "Call FUNCTION with BINDINGS ((name . value-or-nil) …) set in the process
environment, then put the old values back."
  (let ((old (mapcar (lambda (b) (cons (car b) (process-protocol:environment-variable (car b)))) bindings)))
    (flet ((put (pairs)
             (loop for (name . value) in pairs
                   do (if value
                          (setf (process-protocol:environment-variable name) value)
                          (process-protocol:unset-environment-variable name)))))
      (put bindings)
      (unwind-protect (funcall function) (put old)))))

(defparameter *cli-environment*
  '("LISP_MCP_TOOLS" "LISP_MCP_TOOL_LIST" "LISP_MCP_MAX_OUTPUT_LINES" "LISP_MCP_MAX_OUTPUT_CHARS"
    "MCP_PROJECT_ROOT")
  "Variables the command line reads: unset around each case unless it sets one.")

(defun parse-with (args &rest environment)
  (call-with-environment
   (append (loop for (name value) on environment by #'cddr collect (cons name value))
           (loop for name in *cli-environment*
                 unless (member name environment :test #'equal) collect (cons name nil)))
   (lambda () (lisp-mcp::parse-command-line args))))

(deftest cli-refuses-bad-command-lines
  (ok (signals (parse-with '("--tool-lst" "all")) 'stack-cli:cli-error) "an unknown option")
  (ok (signals (parse-with '("--port" "abc")) 'stack-cli:cli-error) "a port that is no integer")
  (ok (signals (parse-with '("--transport" "ftp")) 'stack-cli:cli-error) "a transport not offered")
  (ok (signals (parse-with '("stray")) 'stack-cli:cli-error) "a stray argument"))

(deftest cli-typed-values
  (let ((opts (parse-with '("--root" "/a" "--root" "/b" "--port" "8080" "--verbose" "--no-token"))))
    (ok (equal (getf opts :root) '("/a" "/b")) "--root twice, in order")
    (ok (equal (lisp-mcp::cli-roots opts) '("/a" "/b")))
    (ok (eql (getf opts :port) 8080))
    (ok (eq (getf opts :verbose) t))
    (ok (eq (getf opts :no-token) t))
    (ok (equal (getf opts :transport) "stdio") "defaults")
    (ok (equal (getf opts :host) "127.0.0.1"))))

(deftest cli-environment-fallbacks
  (let ((opts (parse-with '() "LISP_MCP_TOOLS" "code" "LISP_MCP_TOOL_LIST" "live"
                          "LISP_MCP_MAX_OUTPUT_LINES" "40" "LISP_MCP_MAX_OUTPUT_CHARS" "900")))
    (ok (equal (getf opts :tools) "code"))
    (ok (equal (getf opts :tool-list) "live"))
    (ok (eql (getf opts :max-output-lines) 40))
    (ok (eql (getf opts :max-output-chars) 900)))
  (ok (equal (getf (parse-with '("--tools" "image") "LISP_MCP_TOOLS" "code") :tools) "image")
      "an option wins over its variable")
  (ok (signals (parse-with '() "LISP_MCP_MAX_OUTPUT_LINES" "many") 'stack-cli:cli-error)
      "a bad value in a variable")
  (call-with-environment '(("MCP_PROJECT_ROOT" . "/env-root"))
                         (lambda ()
                           (ok (equal (lisp-mcp::cli-roots (lisp-mcp::parse-command-line '())) '("/env-root")))
                           (ok (equal (lisp-mcp::cli-roots (lisp-mcp::parse-command-line '("--root" "/r"))) '("/r"))
                               "--root replaces MCP_PROJECT_ROOT"))))

(deftest cli-help-lists-every-option
  (ok (getf (parse-with '("--help")) :help))
  (let ((usage (with-output-to-string (*standard-output*)
                 (lisp-mcp:main :args '("--help")))))
    (dolist (option '("--transport" "--root" "--tools" "--tool-list" "--max-output-lines"
                      "--max-output-chars" "--verbose" "--spawn" "--attach" "--backend" "--log"
                      "--host" "--port" "--token-file" "--no-token" "--orphan-timeout"))
      (ok (search option usage) option))
    (ok (search "LISP_MCP_TOOLS" usage) "the variables too")))
