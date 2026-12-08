(in-package #:lisp-mcp)

(defun parse-cli (args)
  "Plist from --key value / --flag arguments."
  (loop with out = '()
        while args
        do (let ((a (pop args)))
             (unless (and (> (length a) 2) (string= "--" a :end2 2))
               (error 'bad-argument :message (format nil "Unexpected argument ~A" a)))
             (let ((key (intern (string-upcase (subseq a 2)) :keyword)))
               (push key out)
               (push (if (and args (not (string= "--" (first args) :end2 (min 2 (length (first args))))))
                         (pop args)
                         t)
                     out)))
        finally (return (nreverse out))))

(defvar *http-server* nil
  "The http-server-protocol server MAIN started for --transport http, while it runs.")

(defun wait-for-http-server (server &key (poll 0.5))
  "Block while SERVER runs; stop it when the wait ends, also on an interrupt
(C-c, SIGINT) or a process exit (SIGTERM). → NIL"
  (unwind-protect
       (handler-case
           (loop while (uiop:symbol-call "HTTP-SERVER-PROTOCOL" "RUNNING-P" server)
                 do (sleep poll))
         #+sbcl (sb-sys:interactive-interrupt () nil))
    (uiop:symbol-call "HTTP-SERVER-PROTOCOL" "STOP" server)
    (setf *http-server* nil))
  nil)

;;; #27: macOS editors with an in-process crash reporter (Zed) hand their Mach
;;; task exception port to the processes they spawn. SBCL gets its traps
;;; (brk on arm64: pending interrupts, internal errors, breakpoints) as
;;; signals only when no port takes them, so with that port in place a trap
;;; repeats forever and the server spins. MAIN clears the ports for the
;;; exception types the kernel maps to signals (BAD_ACCESS, BAD_INSTRUCTION,
;;; ARITHMETIC, EMULATION, SOFTWARE, BREAKPOINT: mask #x7e) with
;;; MACH_PORT_NULL, EXCEPTION_DEFAULT and THREAD_STATE_NONE; spawned images
;;; inherit the cleared ports. Same call as cl-repo's launcher (cl-repository#152).

(defun reset-inherited-exception-ports ()
  "Clear this task's Mach exception ports for the signal-mapped exception
types (SBCL on macOS). → T when the call succeeded, NIL elsewhere or on failure."
  #+(and sbcl darwin)
  (ignore-errors
   (zerop (sb-alien:alien-funcall
           (sb-alien:extern-alien "task_set_exception_ports"
                                  (function sb-alien:int sb-alien:unsigned sb-alien:unsigned
                                            sb-alien:unsigned sb-alien:int sb-alien:int))
           (sb-alien:extern-alien "mach_task_self_" sb-alien:unsigned)
           #x7e 0 1 #+arm64 5 #-arm64 13)))
  #-(and sbcl darwin) nil)

(defun main (&key (args (uiop:command-line-arguments)))
  "Entry point: lisp-mcp [--transport stdio|http] [--root DIR] [--host H] [--port P]
[--spawn swank|slynk|python|node|shell|powershell] [--attach HOST:PORT] [--backend swank|slynk]
[--max-output-lines N] [--max-output-chars N] (or LISP_MCP_MAX_OUTPUT_LINES / _CHARS)
[--verbose] (or LISP_MCP_VERBOSE=1): verbose output by default.
[--tools GROUPS] (or LISP_MCP_TOOLS): comma list of source, edit, output, repl,
debug, inspect, jobs, or the presets code (source,edit,output), image
(repl,debug,inspect,jobs,output) and all (the default)."
  (reset-inherited-exception-ports) ; #27, before anything traps
  (let* ((opts (parse-cli args))
         (root (or (getf opts :root) (uiop:getenv "MCP_PROJECT_ROOT") (uiop:getcwd)))
         (tools (let ((spec (or (getf opts :tools) (uiop:getenv "LISP_MCP_TOOLS"))))
                  (and (stringp spec) (plusp (length (string-trim " " spec))) spec)))
         (server (make-lisp-mcp-server :root root :tools tools)))
    (configure-output-limits :lines (getf opts :max-output-lines) :chars (getf opts :max-output-chars)
                             :verbose (getf opts :verbose))
    (alexandria:when-let ((backend (getf opts :spawn)))
      (let ((c (spawn-session (mcp:json-object "backend" backend))))
        (add-connection (fresh-connection-name backend) c)))
    (alexandria:when-let ((attach (getf opts :attach)))
      (let* ((colon (position #\: attach :from-end t))
             (c (repl:repl-connect (backend-named (getf opts :backend))
                                   :host (if colon (subseq attach 0 colon) "127.0.0.1")
                                   :port (parse-integer attach :start (if colon (1+ colon) 0)))))
        (add-connection "attached-1" c)))
    (if (string-equal (getf opts :transport "stdio") "http")
        (let ((host (getf opts :host "127.0.0.1"))
              (port (parse-integer (getf opts :port "3000"))))
          (unless (find-package "MCP-BACKEND-STREAMABLE-HTTP")
            (asdf:load-system "lisp-mcp/http"))
          (uiop:symbol-call "MCP-BACKEND-STREAMABLE-HTTP" "USE-STREAMABLE-HTTP-MCP-BACKEND")
          ;; the backend's serve returns once the listener runs: wait here, or the
          ;; process (a saved executable, the .ros script) ends with MAIN
          (setf *http-server* (mcp:mcp-serve server :host host :port port))
          (format *error-output* "~&lisp-mcp: listening on http://~A:~D/~%" host port)
          (finish-output *error-output*)
          (wait-for-http-server *http-server*))
        (progn
          (mcp-backend-stdio:use-stdio-mcp-backend)
          (mcp:mcp-serve server)))))
