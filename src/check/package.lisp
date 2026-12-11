(defpackage #:lisp-mcp/check
  (:use #:cl)
  (:local-nicknames (#:src #:lisp-source-protocol))
  (:documentation "lisp-check: lisp-source-protocol's reader check, lint and
re-indenter as a command for the shell and CI (lisp-mcp#42).")
  (:export #:main
           #:run
           #:source-files
           #:finding
           #:finding-file
           #:finding-line
           #:finding-column
           #:finding-severity
           #:finding-rule
           #:finding-message
           #:check-files
           #:format-source
           #:format-files
           #:usage-error))
