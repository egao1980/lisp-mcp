(defpackage #:lisp-mcp
  (:use #:cl)
  (:local-nicknames (#:src #:lisp-source-protocol)
                    (#:repl #:repl-protocol)
                    (#:mcp #:mcp-protocol)
                    (#:fs #:cl-stack-pathlib)
                    (#:logic #:logic-protocol)
                    (#:sql #:sql-protocol))
  (:export #:make-lisp-mcp-server
           #:lisp-mcp-state
           #:*state*
           #:state-root
           #:resolve-project-path
           #:parse-locator
           #:path-outside-root
           #:path-in-read-only-root
           #:offending-read-root
           #:unknown-connection
           #:no-connection
           #:main
           ;; H4a form scanner (pure)
           #:form-resources
           #:serve-http
           ;; #153: the in-process interface (lisp-mcp/agent)
           ;; catalog
           #:tool-catalog #:find-tool
           #:tool-def-name #:tool-def-description #:tool-def-schema
           #:tool-def-group #:tool-def-annotations
           #:tool-schema #:served-handler #:visible-tool-names
           #:image-tools-p #:group-on-p #:server-instructions #:*server*
           ;; #184: every tool group, and the repl-spawn backends
           #:*tool-groups* #:*backends*
           ;; state
           #:make-state #:close-state #:state-lock #:state-jobs #:state-tool-groups
           #:state-entries #:state-default-connection
           #:state-connection-hook #:state-job-hook
           ;; connections
           #:find-connection #:connection-named #:entry-name #:entry-connection
           #:registered-name #:connection-language #:note-connection-language
           #:lisp-connection-p #:disconnect-connection #:remove-connection
           #:process-stopped-p #:connections-snapshot
           ;; jobs
           #:job-id #:job-state #:job-summary #:job-end-phrase #:job-seconds
           #:job-result #:job-connection #:job-connection-of #:job-running-p
           #:job-interrupt-thread
           ;; arguments and conditions
           #:arg #:arg-string #:arg-int #:arg-bool #:bad-argument #:lisp-mcp-error
           ;; source and debugger text
           #:read-project-file #:locate-in #:render-debugger
           #:*verbose* #:*terse-frames* #:source-features))
