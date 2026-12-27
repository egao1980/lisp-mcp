(in-package #:lisp-mcp/tests)

;;; #148: the ui tools (ui-list, ui-tree, ui-find, ui-act, ui-wait, ui-capture)
;;; and the resource lisp-ui://{run}/tree, over ui-protocol 0.3.0's agent access.
;;; Every test drives a spawned image that loads ui-protocol's headless backend
;;; and gallery; lisp-mcp itself never loads them. A headless run's UI thread is
;;; the thread that made it, so the image hosts each run on a thread of its own
;;; (HOST-UI below) that steps the run and moves its virtual clock with real time.

(defun dependency-name (spec)
  "The system name in an ASDF dependency SPEC: a name, (:version name v) or
(:feature f spec); NIL for anything else."
  (cond ((or (stringp spec) (symbolp spec)) (string-downcase spec))
        ((and (consp spec) (eq (first spec) :version)) (dependency-name (second spec)))
        ((and (consp spec) (eq (first spec) :feature)) (dependency-name (third spec)))))

(defun system-closure (names)
  "NAMES and every system they depend on, as this image's ASDF finds them
(the definitions are read, nothing is loaded)."
  (let ((seen '()))
    (labels ((walk (name)
               (unless (member name seen :test #'string=)
                 (let ((system (asdf:find-system name nil)))
                   (when system
                     (push name seen)
                     (dolist (spec (append (asdf:system-defsystem-depends-on system)
                                           (asdf:system-depends-on system)))
                       (let ((dependency (dependency-name spec)))
                         (when dependency (walk dependency)))))))))
      (mapc #'walk names))
    (nreverse seen)))

(defparameter *ui-systems* '("ui-protocol" "ui-protocol/headless" "ui-protocol/gallery")
  "What the image under test loads.")

(defparameter *ui-fixture*
  "(progn
  (defun cl-user::host-ui (name program &rest keys)
    (let ((ready nil))
      (bt:make-thread
       (lambda ()
         (let ((run (apply (function stack-ui-headless:make-headless-ui)
                           (stack-ui-gallery:gallery-program program) :name name keys)))
           (setf ready t)
           (loop while (stack-ui:ui-run-live-p run)
                 do (sleep 0.05)
                    (stack-ui:ui-run-step run)
                    (stack-ui-headless:ui-advance run 0.05))))
       :name (concatenate (quote string) \"ui host \" name))
      (loop until ready do (sleep 0.01))
      name))
  (defvar cl-user::*records* nil)
  (defclass cl-user::memo-log () ())
  (defmethod stack-log:backend-log ((b cl-user::memo-log) level logger-name message
                                    &key fields layout format)
    (declare (ignore logger-name layout format))
    (push (list level message fields) cl-user::*records*))
  (setf stack-log:*log-backend* (make-instance (quote cl-user::memo-log))
        stack-log:*log-async* nil
        stack-log:*log-level* :info
        stack-log:*log-filters* nil)
  :fixture-ready)"
  "Image side of the tests: HOST-UI runs a gallery program headless on its own
UI thread, and a log backend keeps ui-protocol's records in CL-USER::*RECORDS*.")

(defun image-eval (code)
  "repl-eval CODE in the image under test. → (values text error-p)."
  (call "repl-eval" "code" code))

(defun find-ui-systems ()
  "Tell the image under test where this image finds ui-protocol and its dependencies."
  (image-eval (or (repl-protocol:system-registry-form (system-closure *ui-systems*))
                  (error "ui-protocol is not installed where this image looks (lisp-mcp.asd lists it under :cl-repo :ci :with)"))))

(defun call-with-ui-image (function)
  (with-project (root)
    (call "repl-spawn")
    (unwind-protect
         (progn
           (find-ui-systems)
           (dolist (system (rest *ui-systems*))
             (call "repl-load-system" "system" system))
           (unless (search ":FIXTURE-READY" (image-eval *ui-fixture*))
             (error "the ui fixture did not load"))
           (funcall function))
      (call "repl-disconnect"))))

(defmacro with-ui-image (() &body body)
  "Run BODY against a spawned image with ui-protocol, its headless backend, the
gallery and the fixture loaded."
  `(call-with-ui-image (lambda () ,@body)))

(defun host (name program &optional (keys ""))
  "Start gallery PROGRAM (a keyword) as run NAME in the image; KEYS is Lisp
text for more MAKE-HEADLESS-UI arguments."
  (let ((text (image-eval (format nil "(cl-user::host-ui ~S ~S ~A)" name program keys))))
    (unless (search name text) (error "run ~A did not start: ~A" name text))
    name))

(defun keys (&rest keys)
  "A key path as the tools take it: a JSON array."
  (coerce keys 'vector))

(defun tools-call (name arguments &optional responses)
  "tools/call as a client sends it, with RESPONSES as its inputResponses.
→ the result object."
  (apply #'dispatch "tools/call" "name" name "arguments" arguments
         (and responses (list "inputResponses" responses))))

(defun result-text (result)
  (format nil "~{~A~}" (map 'list (lambda (c) (gethash "text" c)) (gethash "content" result))))

(defparameter *guarded-policy*
  ":agent-access (stack-policy:make-policy :name \"counter-agent\" :rules (quote ((cl-user::permit :id \"read\" :action \"read\") (cl-user::ask :id \"ask-before-inc\" :action \"click\" :resource \"main/inc\") (cl-user::forbid :id \"never-dec\" :action \"click\" :resource \"main/dec\"))))"
  "Reading is free, a click on + asks, a click on - is forbidden.")

;;; Listing: the ui tools show once an image has ui-protocol.

(deftest ui-tools-show-once-the-image-has-ui-protocol
  (with-project (root)
    (ok (not (listed-p "ui-list")) "no connection: hidden")
    (call "repl-spawn")
    (unwind-protect
         (progn
           (ok (listed-p "repl-eval"))
           (ok (not (listed-p "ui-list")) "a Lisp image without ui-protocol: hidden")
           (multiple-value-bind (text error-p) (call "ui-list")
             (ok error-p "called anyway: a tool error")
             (ok (search "ui-protocol" text) "that names ui-protocol"))
           (find-ui-systems)
           (with-notifications (sent)
             ;; loaded through repl-eval, not repl-load-system
             (call "repl-eval" "code" "(asdf:load-system \"ui-protocol/headless\")"
                   "timeout" 300) ; 30 s and more with nothing compiled yet
             (ok (= 1 sent) "one tools/list_changed when ui-protocol appears")
             (dolist (tool '("ui-list" "ui-tree" "ui-find" "ui-act" "ui-wait"))
               (ok (listed-p tool) (format nil "~A listed" tool)))
             (ok (not (listed-p "ui-capture")) "ui-capture: no backend with :capture")
             (image-eval "(+ 1 2)")
             (ok (= 1 sent) "nothing more to tell"))
           (multiple-value-bind (text error-p) (call "ui-list")
             (ok (not error-p))
             (ok (search "No live UI runs" text))))
      (call "repl-disconnect"))
    (ok (not (listed-p "ui-list")) "disconnected: hidden again")))

;;; Reading: ui-list, ui-tree, ui-find and the resource.

(deftest ui-list-tree-and-find
  (with-ui-image ()
    (ok (listed-p "ui-tree") "listed after repl-load-system")
    (host "counter" :counter ":agent-access :act")
    (host "form" :form)
    (let ((runs (call "ui-list")))
      (ok (search "counter" runs))
      (ok (search "\"Counter\"" runs) "the title")
      (ok (search "headless" runs :test #'char-equal) "the backend")
      (ok (search "act" runs) "the access level")
      (ok (search "\"Form\"" runs)))
    (multiple-value-bind (tree error-p) (call "ui-tree" "run" "counter")
      (ok (not error-p))
      (ok (search (format nil "window \"Counter\" [main]~%") tree))
      (ok (search (format nil "  text \"Count: 0\" [main count]~%") tree))
      (ok (search (format nil "  button \"+\" [main inc]~%") tree))
      (ok (search "  button \"-\" [main dec] (disabled)" tree)))
    ;; which run?
    (multiple-value-bind (text error-p) (call "ui-tree")
      (ok error-p "two live runs and no run argument")
      (ok (and (search "counter" text) (search "form" text)) "the error lists them"))
    (multiple-value-bind (text error-p) (call "ui-tree" "run" "nope")
      (ok error-p "an unknown run")
      (ok (and (search "nope" text) (search "counter" text) (search "form" text))))
    ;; depth, root and the data form
    (ok (search "form [main profile] (5 children not shown)" (call "ui-tree" "run" "form" "depth" 1)))
    (let ((node (call "ui-tree" "run" "form" "path" (keys "main" "profile" "color"))))
      (ok (search "combobox \"Colour\" [main profile color] = \"red\"" node))
      (ok (not (search "textbox" node)) "only that subtree"))
    (let ((data (call "ui-tree" "run" "form" "path" (keys "main" "profile" "color") "verbose" t)))
      ;; the node as data: every state key and the actions
      (dolist (part '(":role" ":combobox" ":options" "\"green\"" ":actions" ":change" ":focus"))
        (ok (search part data :test #'char-equal) part)))
    ;; ui-find: each criterion
    (let ((found (call "ui-find" "run" "form" "role" "textbox")))
      (ok (search "[\"main\",\"profile\",\"name\"]" found))
      (ok (search "textbox \"Name\"" found) "role and name after the path")
      (ok (not (search "\"age\"" found))))
    (ok (search "[\"main\",\"profile\",\"news\"]" (call "ui-find" "run" "form" "contains" "NEWS")))
    (let ((found (call "ui-find" "run" "counter" "role" "button" "name" "+")))
      (ok (search "[\"main\",\"inc\"]" found))
      (ok (not (search "[\"main\",\"dec\"]" found))))
    (let ((found (call "ui-find" "run" "form" "role" "button" "within" (keys "main" "profile"))))
      (ok (search "[\"main\",\"profile\",\"save\"]" found)))
    (ok (search "[\"main\",\"profile\",\"color\"]" (call "ui-find" "run" "form" "class" "select-input")))
    (ok (search "[\"main\",\"profile\",\"color\"]"
                (call "ui-find" "run" "form" "class" "stack-ui:select-input")))
    (multiple-value-bind (text error-p) (call "ui-find" "run" "counter" "name" "zzz")
      (ok (not error-p) "no match is not an error")
      (ok (search "No match" text)))
    (multiple-value-bind (text error-p) (call "ui-find" "run" "form" "class" "no-such-class-zz")
      (ok error-p "an unknown class")
      (ok (search "no-such-class-zz" text :test #'char-equal)))
    ;; the resource reads the same outline
    (ok (search "button \"+\" [main inc]" (resource-text "lisp-ui://counter/tree")))
    (ok (search "textbox \"Name\"" (resource-text "lisp-ui://form/tree")))))

;;; Acting: results name what changed; a printed path is the next call's path.

(deftest ui-act-changes-and-paths
  (with-ui-image ()
    (host "counter" :counter ":agent-access :act")
    (host "form" :form ":agent-access :act")
    (host "todo" :todo ":agent-access :act")
    (host "windows" :windows ":agent-access :act")
    ;; a click: ops, changed paths, and the changed subtrees re-read
    (multiple-value-bind (text error-p)
        (call "ui-act" "run" "counter" "path" (keys "main" "inc") "action" "click")
      (ok (not error-p))
      (ok (search "2 ops" text))
      (ok (search "[\"main\",\"count\"]" text))
      (ok (search "[\"main\",\"dec\"]" text))
      (ok (search "text \"Count: 1\" [main count]" text) "the changed subtree's outline"))
    ;; values: a string, true, then :submit reads the fields
    (multiple-value-bind (text error-p)
        (call "ui-act" "run" "form" "path" (keys "main" "profile" "name") "action" "change" "value" "Ada")
      (ok (not error-p))
      (ok (search "0 ops" text) "an echo is no op"))
    (ok (not (nth-value 1 (call "ui-act" "run" "form" "path" (keys "main" "profile" "news")
                                "action" "change" "value" t))))
    (ok (search "checkbox \"Newsletter\" [main profile news] (checked)" (call "ui-tree" "run" "form")))
    (let ((text (call "ui-act" "run" "form" "path" (keys "main" "profile") "action" "submit")))
      (ok (search "[\"main\",\"status\"]" text))
      (ok (search "Saved Ada" text)))
    ;; a file chooser takes an array of strings, an alert a button label
    (ok (search "[\"main\",\"chooser\"]"
                (call "ui-act" "run" "windows" "path" (keys "main" "bar" "file" "open") "action" "click")))
    (let ((text (call "ui-act" "run" "windows" "path" (keys "main" "chooser") "action" "choose"
                      "value" (vector "/tmp/a.lisp" "/tmp/b.asd"))))
      (ok (search "closed: [\"main\",\"chooser\"]" text))
      (ok (search "files=2" text)))
    (call "ui-act" "run" "windows" "path" (keys "tray" "tray-menu" "quit") "action" "click")
    (ok (search "answer=NO"
                (call "ui-act" "run" "windows" "path" (keys "main" "confirm") "action" "dismiss" "value" "No")))
    ;; two buttons that read the same: the path tells them apart
    (dotimes (i 2)
      (call "ui-act" "run" "todo" "path" (keys "main" "new") "action" "change" "value" "a")
      (call "ui-act" "run" "todo" "path" (keys "main" "add") "action" "click"))
    (let ((found (call "ui-find" "run" "todo" "name" "Remove a")))
      (ok (search "[\"main\",\"items\",1,\"remove\"]" found) "integer keys print as numbers")
      (ok (search "[\"main\",\"items\",2,\"remove\"]" found)))
    (let ((text (call "ui-act" "run" "todo" "path" (keys "main" "items" 1 "remove") "action" "click")))
      (ok (search "closed: [\"main\",\"items\",1]" text)))
    (let ((tree (call "ui-tree" "run" "todo")))
      (ok (not (search "[main items 1 remove]" tree)) "the first one went")
      (ok (search "[main items 2 remove]" tree) "the second stays"))
    ;; its owner is gone: the same path now says why it cannot act
    (multiple-value-bind (text error-p)
        (call "ui-act" "run" "todo" "path" (keys "main" "items" 1 "remove") "action" "click")
      (ok error-p)
      (ok (search "missing" text))
      (ok (search "[\"main\",\"items\",1,\"remove\"]" text)))
    ;; the other reasons
    (multiple-value-bind (text error-p)
        (call "ui-act" "run" "counter" "path" (keys "main" "count") "action" "click")
      (ok error-p)
      (ok (search "no-handler" text)))
    (call "ui-act" "run" "counter" "path" (keys "main" "dec") "action" "click")
    (multiple-value-bind (text error-p)
        (call "ui-act" "run" "counter" "path" (keys "main" "dec") "action" "click")
      (ok error-p "- is disabled again at 0")
      (ok (search "disabled" text))
      (ok (search "click" text))
      (ok (search "counter" text)))))

;;; Access: the run's policy decides; a refusal and a question are results.

(deftest ui-act-access-and-approval
  (with-ui-image ()
    (host "readonly" :counter)
    (host "closed" :counter ":agent-access :none")
    (host "open" :counter ":agent-access :act")
    (host "guarded" :counter *guarded-policy*)
    (flet ((count-of (run)
             (call "ui-tree" "run" run "path" (keys "main" "count")))
           (click (run key &optional responses)
             (tools-call "ui-act"
                         (mcp:json-object "run" run "path" (keys "main" key) "action" "click")
                         responses))
           (last-caller ()
             (image-eval "(getf (third (first cl-user::*records*)) :caller)")))
      ;; read-only by default: reading works, acting is refused with the reason
      (ok (search "Count: 0" (count-of "readonly")))
      (let ((result (click "readonly" "inc")))
        (ok (gethash "isError" result))
        (ok (search "denied" (result-text result)))
        (ok (search "Decision: forbid" (result-text result)) "policy-explain's text")
        (ok (search "Deciding layer" (result-text result))))
      (ok (search "Count: 0" (count-of "readonly")) "nothing happened")
      ;; :none refuses reading too
      (multiple-value-bind (text error-p) (call "ui-tree" "run" "closed")
        (ok error-p)
        (ok (search "denied" text)))
      ;; the caller is the client's name; a session that sent none is lisp-mcp
      (ok (not (gethash "isError" (click "open" "inc"))))
      (ok (search "\"lisp-mcp\"" (last-caller)))
      ;; :ask, on a session that can be asked: nothing happens, the person is asked
      (let* ((result (click "guarded" "inc"))
             (request (gethash "approve" (or (gethash "inputRequests" result) (mcp:json-object))))
             (params (and request (gethash "params" request)))
             (message (and (hash-table-p params) (gethash "message" params))))
        (ok (equal "input_required" (gethash "resultType" result)))
        (ok (and request (equal "elicitation/create" (gethash "method" request))))
        (ok (stringp message) "the params are a JSON object with a message")
        (ok (and (stringp message) (search "click" message) (search "guarded" message)
                 (search "inc" message) (search "lisp-mcp" message))
            "the message names the caller, the action, the path and the run"))
      (ok (search "Count: 0" (count-of "guarded")) "not done while the question is open")
      ;; the person declines
      (let ((result (click "guarded" "inc"
                           (mcp:json-object "approve" (mcp:json-object "action" "decline")))))
        (ok (gethash "isError" result))
        (ok (search "declined" (result-text result))))
      (ok (search "Count: 0" (count-of "guarded")))
      ;; the person accepts
      (let ((result (click "guarded" "inc"
                           (mcp:json-object "approve" (mcp:json-object "action" "accept")))))
        (ok (not (gethash "isError" result)))
        (ok (search "Count: 1" (result-text result))))
      (ok (search "Count: 1" (count-of "guarded")))
      ;; forbidden stays forbidden, with the rule
      (let ((result (click "guarded" "dec")))
        (ok (gethash "isError" result))
        (ok (search "denied" (result-text result)))
        (ok (search "never-dec" (result-text result))))
      (ok (search "Count: 1" (count-of "guarded")))
      ;; a 2025-11-25 session has no input requests: nobody can be asked
      (dispatch "initialize" "protocolVersion" "2025-11-25" "capabilities" (mcp:json-object)
                "clientInfo" (mcp:json-object "name" "probe-client" "version" "0"))
      (let ((result (click "guarded" "inc")))
        (ok (gethash "isError" result))
        (ok (not (gethash "resultType" result)) "a plain tool result")
        (ok (search "needs approval" (result-text result))))
      (ok (search "Count: 1" (count-of "guarded")))
      ;; and its clientInfo name is the caller from now on
      (ok (not (gethash "isError" (click "open" "inc"))))
      (ok (search "\"probe-client\"" (last-caller))))))

;;; Waiting.

(deftest ui-wait-matches-or-times-out
  (with-ui-image ()
    (host "clock" :clock)
    ;; the clock program counts seconds in [main ticks]: wait for a count it has not reached
    (let* ((now (call "ui-tree" "run" "clock" "path" (keys "main" "ticks")))
           (ticks (parse-integer now :start (1+ (position #\" now)) :junk-allowed t))
           (target (princ-to-string (+ ticks 3))))
      (multiple-value-bind (text error-p)
          (call "ui-wait" "run" "clock" "role" "text" "name" target "timeout" 30)
        (ok (not error-p) (format nil "the ticks text reads ~A, from ~A" target ticks))
        (ok (search "[\"main\",\"ticks\"]" text))
        (ok (search (format nil "text \"~A\"" target) text) "role and name after the path")))
    (multiple-value-bind (text error-p) (call "ui-wait" "run" "clock" "name" "never" "timeout" 1)
      (ok error-p)
      (ok (search "timed out" text))
      (ok (search "never" text) "the error names what it waited for"))))

;;; The resource tells a subscriber about each commit, whoever made it.

(deftest ui-tree-resource-updates
  (with-ui-image ()
    (host "watched" :counter ":agent-access :act")
    (host "other" :counter ":agent-access :act")
    (collecting-notifications (sent)
      (flet ((updates ()
               (count-if (lambda (n)
                           (and (string= (car n) "notifications/resources/updated")
                                (equal "lisp-ui://watched/tree" (gethash "uri" (cdr n)))))
                         sent)))
        (dispatch "resources/subscribe" "uri" "lisp-ui://watched/tree")
        ;; a commit made in the image, not through a ui tool
        (image-eval "(stack-ui:ui-act (list \"main\" \"inc\") :click :run \"watched\")")
        (ok (wait-for (lambda () (plusp (updates)))) "updated after a commit from the image")
        (ok (search "Count: 1" (resource-text "lisp-ui://watched/tree")))
        ;; one made by the ui-act tool
        (let ((before (updates)))
          (call "ui-act" "run" "watched" "path" (keys "main" "inc") "action" "click")
          (ok (wait-for (lambda () (> (updates) before))) "updated after the tool's commit"))
        ;; another run's commits are not this resource's
        (let ((before (updates)))
          (call "ui-act" "run" "other" "path" (keys "main" "inc") "action" "click")
          (sleep 1.5)
          (ok (= before (updates)) "a commit of another run: no update"))
        ;; unsubscribed: quiet
        (dispatch "resources/unsubscribe" "uri" "lisp-ui://watched/tree")
        (let ((before (updates)))
          (call "ui-act" "run" "watched" "path" (keys "main" "inc") "action" "click")
          (sleep 1.5)
          (ok (= before (updates)) "no update after unsubscribe"))))))

;;; A run nobody drives, and ui-capture.

(deftest ui-run-without-a-ui-thread-answers-at-once
  (with-ui-image ()
    ;; a headless run's UI thread is the thread that made it: this eval's worker
    (image-eval "(progn (defparameter cl-user::*orphan* (stack-ui-headless:make-headless-ui (stack-ui-gallery:gallery-program :counter) :name \"orphan\")) :kept)")
    (sleep 0.5)
    (ok (search "orphan" (call "ui-list")) "still a live run")
    (let ((start (get-internal-real-time)))
      (multiple-value-bind (text error-p) (call "ui-tree" "run" "orphan")
        (ok error-p)
        (ok (search "UI thread" text))
        (ok (< (/ (- (get-internal-real-time) start) internal-time-units-per-second) 20)
            "it does not wait for a thread that ended")))))

(deftest ui-capture-needs-the-capability
  (with-ui-image ()
    (host "plain" :counter)
    (call "ui-list")
    (ok (not (listed-p "ui-capture")) "headless has no :capture")
    (multiple-value-bind (text error-p) (call "ui-capture" "run" "plain" "path" (keys "main"))
      (ok error-p)
      (ok (search "unsupported" text)))
    ;; a backend that captures
    (image-eval "(progn
  (defclass cl-user::cam (stack-ui-headless:headless-backend) ())
  (defmethod stack-ui:backend-capabilities ((b cl-user::cam)) (list* :capture t (call-next-method)))
  (defmethod stack-ui:backend-capture ((b cl-user::cam) handle) (declare (ignore handle)) \"PIXELS-4x4\")
  :cam)")
    (with-notifications (sent)
      (host "cam" :counter ":backend (make-instance (quote cl-user::cam))")
      (call "ui-list")
      (ok (listed-p "ui-capture") "listed once a live run can capture")
      (ok (= 1 sent) "with one tools/list_changed"))
    (multiple-value-bind (text error-p) (call "ui-capture" "run" "cam" "path" (keys "main"))
      (ok (not error-p))
      (ok (search "PIXELS-4x4" text)))))
