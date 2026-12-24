(in-package #:lisp-mcp/tests)

;;; Tool groups (--tools / LISP_MCP_TOOLS) and what the catalog costs a client.

(defun stdio-catalog (tools)
  "Serve initialize + tools/list + resources/templates/list over stdio with
groups TOOLS. → (values instructions tool-names tools-list-chars templates)."
  (with-project (root)
    (let ((*server* (lisp-mcp:make-lisp-mcp-server :root root :tools tools :tool-list :all))
          (out (make-string-output-stream)))
      (mcp:backend-mcp-serve (mcp-backend-stdio:make-stdio-mcp-backend) *server*
                             :input (make-string-input-stream
                                     (format nil "~{~A~%~}"
                                             (list (legacy-initialize 1)
                                                   (request 2 "tools/list" (mcp:json-object))
                                                   (request 3 "resources/templates/list" (mcp:json-object)))))
                             :output out)
      (let* ((lines (with-input-from-string (s (get-output-stream-string out))
                      (loop for line = (read-line s nil) while line collect line)))
             (messages (mapcar #'rpc-protocol:decode-message lines))
             (result (lambda (id) (gethash "result" (find id messages :key (lambda (m) (gethash "id" m))))))
             (list-line (find 2 lines :key (lambda (l) (gethash "id" (rpc-protocol:decode-message l))))))
        (values (gethash "instructions" (funcall result 1))
                (map 'list (lambda (h) (gethash "name" h)) (gethash "tools" (funcall result 2)))
                (length list-line)
                (map 'list (lambda (h) (gethash "uriTemplate" h))
                     (gethash "resourceTemplates" (funcall result 3))))))))

(defun names-with-prefix (names &rest prefixes)
  (remove-if-not (lambda (n) (some (lambda (p) (alexandria:starts-with-subseq p n)) prefixes)) names))

;;; #154: a tool is one TOOL-DEFINITION; its slots drive group, job, output and verbose.
(deftest tool-definitions-carry-their-traits
  (let ((eval (lisp-mcp::find-tool "repl-eval"))
        (read (lisp-mcp::find-tool "output-read")))
    (ok (eq :repl (lisp-mcp::tool-def-group eval)))
    (ok (= 60 (lisp-mcp::job-tool-p "repl-eval")))
    (ok (lisp-mcp::verbose-tool-p "repl-eval"))
    (ok (lisp-mcp::tool-def-unbounded read))
    (ok (null (lisp-mcp::job-tool-p "output-read")))
    (ok (equal (mapcar #'lisp-mcp::tool-def-name (lisp-mcp::tool-catalog))
               (reverse (mapcar #'lisp-mcp::tool-def-name lisp-mcp::*tools*))))
    (ok (signals (macroexpand-1 '(lisp-mcp::define-tool "x-tool" (args :group :nope) nil ""))))
    (ok (signals (lisp-mcp::tool-group "no-such-tool") 'lisp-mcp::bad-argument))))

(deftest tool-group-parsing
  (ok (equal (lisp-mcp::parse-tool-groups nil) lisp-mcp::*tool-groups*))
  (ok (equal (lisp-mcp::parse-tool-groups "code") '(:source :edit :output)))
  (ok (equal (lisp-mcp::parse-tool-groups "image") '(:output :repl :debug :inspect :ui :jobs)))
  ;; 0.25.0 (#148): the ui group
  (ok (equal (lisp-mcp::parse-tool-groups "ui") '(:ui)))
  (ok (equal (lisp-mcp::parse-tool-groups " edit , source,edit") '(:source :edit)) "trimmed, catalog order, no duplicates")
  (ok (equal (lisp-mcp::parse-tool-groups "code,jobs") '(:source :edit :output :jobs)))
  (ok (equal (lisp-mcp::parse-tool-groups '(:repl)) '(:repl)))
  (ok (signals (lisp-mcp::parse-tool-groups "source,bogus") 'lisp-mcp::bad-argument))
  (ok (signals (lisp-mcp::parse-tool-groups ",") 'lisp-mcp::bad-argument))
  (ok (signals (lisp-mcp::parse-tool-groups '(:nope)) 'lisp-mcp::bad-argument)))

;;; #156: BAD-ARGUMENT carries a format control; ARG-INT refuses trailing junk.
(deftest bad-argument-and-arg-int
  (let ((c (handler-case (lisp-mcp::bad-argument "~A must be ~(~A~)" "n" :odd)
             (lisp-mcp::bad-argument (c) c))))
    (ok (typep c 'simple-condition))
    (ok (equal "n must be odd" (princ-to-string c))))
  (flet ((args (v) (mcp:json-object "n" v)))
    (ok (eql 12 (lisp-mcp::arg-int (args "12") "n")))
    (ok (eql 12 (lisp-mcp::arg-int (args " 12 ") "n")))
    (ok (eql 3 (lisp-mcp::arg-int (args 3.0) "n")))
    (ok (eql 7 (lisp-mcp::arg-int (args nil) "n" 7)) "absent: the default")
    (ok (signals (lisp-mcp::arg-int (args "12abc") "n") 'lisp-mcp::bad-argument) "trailing junk")
    (ok (signals (lisp-mcp::arg-int (args "abc") "n") 'lisp-mcp::bad-argument))
    (ok (signals (lisp-mcp::arg-int (args 2.5) "n") 'lisp-mcp::bad-argument))))

(deftest code-preset-offers-only-static-tools
  (multiple-value-bind (instructions names bytes templates) (stdio-catalog "code")
    (ok (names-with-prefix names "source-"))
    (ok (member "edit" names :test #'string=))
    (ok (member "output-read" names :test #'string=))
    (ok (null (names-with-prefix names "repl-" "debug-" "inspect" "job-")) "no image tools")
    (ok (search "Locator:" instructions))
    (ok (not (search "repl-spawn" instructions)) "instructions skip the image")
    (ok (not (search "compile=true" instructions)))
    (ok (not (search "repl://" instructions)))
    (ok (member "lisp-source:///{+path}" templates :test #'string=))
    (ok (not (find-if (lambda (u) (alexandria:starts-with-subseq "repl://" u)) templates)))
    ;; 0.5.0: 5344; 0.10.0 (one edit tool): 5343 → 3332; 0.11.0: 3318
    (ok (< bytes 3400) (format nil "code catalog ~D bytes" bytes))))

(deftest code-preset-drops-image-arguments
  (with-project (root)
    (let* ((*server* (lisp-mcp:make-lisp-mcp-server :root root :tools "code"))
           (props (lambda (name)
                    (gethash "properties"
                             (mcp:mcp-tool-input-schema
                              (find name (mcp:list-tools *server*) :key #'mcp:mcp-tool-name :test #'string=))))))
      (ok (not (gethash "compile" (funcall props "edit"))))
      (ok (not (gethash "connection" (funcall props "edit"))))
      (ok (not (gethash "live" (funcall props "source-outline"))))
      (ok (gethash "expected_hash" (gethash "properties" (gethash "items" (gethash "edits" (funcall props "edit")))))))
    ;; the full server still has them, so the copy did not change the shared schema
    (let* ((*server* (lisp-mcp:make-lisp-mcp-server :root root))
           (edit (find "edit" (mcp:list-tools *server*) :key #'mcp:mcp-tool-name :test #'string=)))
      (ok (gethash "compile" (gethash "properties" (mcp:mcp-tool-input-schema edit)))))))

(deftest image-preset-offers-only-image-tools
  (multiple-value-bind (instructions names bytes templates) (stdio-catalog "image")
    (ok (member "repl-eval" names :test #'string=))
    (ok (member "debug-backtrace" names :test #'string=))
    (ok (member "inspect" names :test #'string=))
    (ok (member "job-wait" names :test #'string=))
    (ok (member "output-read" names :test #'string=))
    ;; 0.25.0 (#148): the ui tools and their resource come with the image preset (+2700 bytes)
    (ok (member "ui-act" names :test #'string=))
    (ok (member "lisp-ui://{run}/tree" templates :test #'string=))
    (ok (search "ui-tree" instructions))
    (ok (null (names-with-prefix names "source-" "edit")) "no static tools")
    (ok (search "repl-spawn" instructions))
    (ok (search "repl://connections" instructions))
    (ok (not (search "Locator:" instructions)) "no edit rules")
    (ok (not (search "lisp-source://" instructions)))
    (ok (member "repl://{connection}/debugger" templates :test #'string=))
    (ok (not (member "lisp-source:///{+path}" templates :test #'string=)))
    ;; 0.22.0: 14000 → 14100 (repl-connect adopt, #118)
    (ok (< bytes 16800) (format nil "image catalog ~D bytes" bytes))))

(deftest each-group-alone
  ;; size budget per group, in bytes of the tools/list response
  ;; 0.8.0: repl 6500 → 7600 (the other runtimes)
  ;; 0.10.0: edit 3800 → 1300 (seven edit tools, 3280 bytes → one, 1269)
  ;; 0.16.0: repl 7600 → 7650 (repl-eval's thread)
  ;; 0.20.0: inspect 2300 → 2400 (inspector handles, #109)
  (loop for (group budget) in
        ;; 0.22.0: repl 7650 → 7750 (repl-connect adopt, #118)
        '(("source" 2000) ("edit" 1300) ("output" 600) ("repl" 7750)
          ("debug" 3000) ("inspect" 2400) ("jobs" 1000)
          ;; 0.25.0 (#148): six ui tools
          ("ui" 2700))
        do (multiple-value-bind (instructions names bytes) (stdio-catalog group)
             (ok names)
             (ok (every (lambda (n) (eq (lisp-mcp::tool-group n)
                                        (first (lisp-mcp::parse-tool-groups group))))
                        names)
                 (format nil "~A has only its own tools" group))
             (ok (plusp (length instructions)))
             (ok (<= bytes budget) (format nil "~A catalog ~D bytes (budget ~D)" group bytes budget)))))

(deftest whole-catalog-budget
  (multiple-value-bind (instructions names bytes) (stdio-catalog nil)
    ;; 0.10.0: seven edit tools became one
    (ok (= (length names) 57) (format nil "~D tools" (length names)))
    ;; 0.4.1 sent 36.8 KB for 63 tools; half of that at most.
    ;; 0.8.0: +0.8 KB for the other runtimes (repl-trace, backend / program /
    ;; token / url, `context` next to `package`)
    ;; 0.10.0: 18707 → 16516 with one edit tool
    ;; 0.15.0: +40 for repl-spawn's directory (#71)
    ;; 0.16.0: +80 for repl-eval's thread (repl-protocol 0.8.0)
    ;; 0.22.0: +80 for repl-connect adopt (#118)
    (ok (<= bytes 19800) (format nil "catalog ~D bytes (0.25.0, #148: +2700 for the six ui tools)" bytes))
    ;; 0.7.7: +38 chars to name the sha256 form of expected_hash
    ;; 0.8.0: +150 for the runtimes and `context`
    ;; 0.10.0: 1878 → 2316, the edit op table (out of the tool schemas)
    ;; 0.11.0: 2316 → 2573, patterns and where first/last
    ;; 0.14.0: 2573 → 2616, tools show once a connection can run them
    (ok (<= (length instructions) 2910) (format nil "instructions ~D chars (0.25.0, #148: +260 for UI)" (length instructions)))
    (dolist (part '("SOURCE" "EDIT" "LIVE" "DEBUG" "INSPECT" "UI" "JOBS" "LONG OUTPUT" "Locator:" "compile=true" "live=true" "sha256:<64 hex>"
                    "python" "context is package" "rename-symbol (symbol, new_name"))
      (ok (search part instructions) part))))
