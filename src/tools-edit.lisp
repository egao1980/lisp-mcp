(in-package #:lisp-mcp)

;;; The edit tool: a list of structural operations, run in order on the text
;;; the earlier ones left. Every step re-reads its result and is refused if it
;;; would add a reader error or paren imbalance; nothing is written unless all
;;; of them succeed.

(defparameter +expected-hash+ '("expected_hash" "string" nil))
(defparameter +dry-run+ '("dry_run" "boolean" nil))
(defparameter +compile+ '("compile" "boolean" nil))
(defparameter +edit-connection+ '("connection" "string" nil))

(defun squeeze-space (string)
  (format nil "~{~A~^ ~}"
          (remove "" (uiop:split-string string :separator '(#\Space #\Tab #\Newline #\Return))
                  :test #'string=)))

(defun first-lines (text count)
  (let ((lines (uiop:split-string text :separator '(#\Newline))))
    (if (<= (length lines) count)
        text
        (format nil "~{~A~%~}… (~D more lines)" (subseq lines 0 count) (- (length lines) count)))))

(defun stale-hint (parsed name node args &key actual expected (kind "hash"))
  "Message for a stale expected_hash: whether the edit looks already applied,
and the form as it now reads, so the retry needs no re-read. KIND names the
hash compared (source-read's hash or the whole file's sha256)."
  (with-text (s)
    (format s "~A changed since it was read: its ~A is now ~A, expected_hash was ~A."
            name kind actual expected)
    (let ((code (arg-string args "code")))
      (when (and code (plusp (length (squeeze-space code)))
                 (search (squeeze-space code) (squeeze-space (src:source-string (src:parsed-source-text parsed)))))
        (format s " The new code is already in the file: this edit may already be applied.")))
    (when node
      (format s "~%The form now reads (~A):~%~A" (path-string node) (first-lines (src:node-text node) 40)))
    (format s "~%If that is still the form you mean, retry with expected_hash ~A; otherwise re-read it with source-read.~%"
            (src:parsed-source-hash parsed))))

;;; expected_hash takes two forms: source-read's 16-hex file hash (FNV-1a of
;;; the text, lisp-source-protocol's TEXT-HASH) and the whole-file
;;; "sha256:<64 hex>" digest that agent-tools' read / write / edit return
;;; (cl-stack-pathlib's OCTETS-HASH of the file's bytes). A sha256 digest means
;;; what it means to agent-tools: it matches the file's bytes on disk.

(defun hex-digits-p (string &key (start 0))
  (and (< start (length string))
       (every (lambda (c) (digit-char-p c 16)) (subseq string start))))

(defun sha256-digest-p (hash)
  (and (= (length hash) 71)
       (string-equal "sha256:" hash :end2 7)
       (hex-digits-p hash :start 7)))

(defun file-sha256 (path)
  "The whole file's \"sha256:<64 hex>\" digest, as agent-tools' read gives it."
  (fs:octets-hash (alexandria:read-file-into-byte-vector path)))

(defun expected-source-hash (given parsed name node args)
  "GIVEN (an expected_hash argument) as the source hash COMMIT-PLAN checks, or
NIL for none. A sha256 digest is compared with the file on disk: a match
stands for the file's current source hash, a mismatch is a stale file. Any
other form is a BAD-ARGUMENT that says which forms are taken."
  (let ((hash (and given (string-trim '(#\Space #\Tab #\Newline #\Return) given))))
    (cond ((or (null hash) (zerop (length hash))) nil)
          ((and (= (length hash) 16) (hex-digits-p hash)) (string-downcase hash))
          ((sha256-digest-p hash)
           (let ((path (src:parsed-source-path parsed))
                 (digest (string-downcase hash)))
             (let ((actual (file-sha256 path)))
               (unless (string= digest actual)
                 (error 'bad-argument
                        :message (stale-hint parsed name node args
                                             :kind "whole-file sha256" :actual actual :expected hash)))
               (src:text-hash (alexandria:read-file-into-string path :external-format :utf-8)))))
          (t (error 'bad-argument
                    :message (format nil "expected_hash ~S is not a file hash. Pass the 16-hex-digit hash from source-read, or the whole-file sha256:<64 hex> digest from read; re-read ~A for either.~%"
                                     given name))))))

(defun compile-forms (forms parsed args)
  "Compiler notes for FORMS (top-level nodes of PARSED), compiled in the
image; a note when there is no image, or it is not a Lisp one. Stops at a
debugger entry."
  (if (null forms)
      ""
      (handler-case
          (let ((c (find-connection (arg-string args "connection"))))
            (if (not (lisp-connection-p c))
                (format nil "compile skipped: ~A is a ~(~A~) session, not a Lisp image~%"
                        (registered-name c) (connection-language c))
                (with-text (s)
                  (dolist (form forms)
                    (let ((compiled (repl:repl-compile-string c (src:node-text form)
                                                              :package (src:package-at parsed (src:node-start form))
                                                              :filename (namestring (src:parsed-source-path parsed))
                                                              :position (src:node-start form))))
                      (write-string (render-compile compiled :label (format nil "compiled ~A" (path-string form))) s)
                      (when (typep compiled 'repl:debugger-state) (return)))))))
        ((or no-connection unknown-connection) (e)
          (format nil "compile skipped: ~A~%" e)))))

(defun indented-for-project (function &optional pathname)
  "Call FUNCTION with indentation prepared from the image and the macros of
PATHNAME's repository (the root's without PATHNAME; #82)."
  (ensure-project-indentation pathname)
  (funcall function))

(defun backward-p (args)
  (string-equal (arg-string args "direction" "forward") "backward"))

(defun node-plan (op parsed node args)
  "Edit plan of the one-form OP on NODE of PARSED."
  (alexandria:switch (op :test #'string-equal)
    ("wrap" (src:wrap-node parsed node (let ((h (arg-string args "head"))) (and h (plusp (length h)) h))))
    ("splice" (src:splice-node parsed node))
    ("raise" (src:raise-node parsed node))
    ("slurp" (if (backward-p args) (src:slurp-backward parsed node) (src:slurp-forward parsed node)))
    ("barf" (if (backward-p args) (src:barf-backward parsed node) (src:barf-forward parsed node)))
    ("transpose" (src:transpose-nodes parsed node))))

;;; A batch keeps each file's text as the items so far left it.

(defparameter *edit-ops*
  '("replace" "insert" "delete" "wrap" "splice" "raise" "slurp" "barf" "transpose"
    "move" "repair" "rename-symbol" "add-export" "new-file"))

(defclass batch-file ()
  ((name :initarg :name :reader batch-file-name)
   (path :initarg :path :reader batch-file-path)
   (original :initarg :original :reader batch-file-original
             :documentation "The parsed file before the call; NIL for one the call creates.")
   (current :initarg :current :accessor batch-file-current
            :documentation "The parsed text the items so far left.")
   (plans :initform '() :accessor batch-file-plans
          :documentation "Applied plans, newest first.")
   (touched :initform (make-hash-table :test #'equal) :reader batch-file-touched
            :documentation "Texts of the top-level forms the items wrote into.")))

(defstruct (edit-batch (:conc-name batch-))
  (files (make-hash-table :test #'equal))
  (order '()))

(defun batch-add (batch key file)
  (push key (batch-order batch))
  (setf (gethash key (batch-files batch)) file))

(defun batch-key (path)
  (namestring (resolve-project-path path :must-exist nil)))

(defun batch-entry (batch path)
  "BATCH's state of project file PATH, read on first use."
  (let ((key (batch-key path)))
    (or (gethash key (batch-files batch))
        (multiple-value-bind (parsed name) (read-project-file path)
          (batch-add batch key (make-instance 'batch-file :name name :path (src:parsed-source-path parsed)
                                                          :original parsed :current parsed))))))

(defun batch-entry-of (batch parsed)
  "BATCH's state of the file PARSED (a plan's source) was read from."
  (let* ((path (src:parsed-source-path parsed))
         (key (namestring path)))
    (or (gethash key (batch-files batch))
        (batch-add batch key (make-instance 'batch-file :name (relative-name path) :path path
                                                        :original parsed :current parsed)))))

(defun touched-forms (plan new)
  "Top-level forms of NEW (PLAN's verified result) that PLAN's edits wrote into."
  (let ((delta 0) (spans '()))
    (dolist (e (sort (copy-list (src:edit-plan-edits plan)) #'< :key #'src:text-edit-start))
      (let ((start (+ (src:text-edit-start e) delta))
            (size (length (src:text-edit-replacement e))))
        (push (cons start (+ start size)) spans)
        (incf delta (- size (- (src:text-edit-end e) (src:text-edit-start e))))))
    (remove-if-not (lambda (form)
                     (some (lambda (span) (and (< (car span) (src:node-end form))
                                               (> (cdr span) (src:node-start form))))
                           spans))
                   (src:parsed-source-forms new))))

(defun batch-apply (batch plan)
  "Verify PLAN on its file's current text and make the result current."
  (let ((file (batch-entry-of batch (src:edit-plan-parsed plan))))
    (unless (eq (src:edit-plan-parsed plan) (batch-file-current file))
      (error "~A: a plan made on an older text of the file" (batch-file-name file)))
    (let ((new (src:verify-plan plan)))
      (dolist (form (touched-forms plan new))
        (setf (gethash (src:node-text form) (batch-file-touched file)) t))
      (setf (batch-file-current file) new))
    (push plan (batch-file-plans file))
    file))

(defun check-batch-hash (file given args &optional locator)
  "Signal a stale-hash BAD-ARGUMENT unless GIVEN (an expected_hash, or NIL)
matches FILE as it was before the call. LOCATOR's form in that text, if any,
goes in the hint."
  (let ((original (batch-file-original file))
        (name (batch-file-name file)))
    (when (and given (plusp (length (string-trim " " given))))
      (unless original
        (error 'bad-argument :message (format nil "~A is created by this call: it has no expected_hash" name)))
      (let* ((node (and locator
                        ;; an earlier item may have made the form: no hint then
                        (handler-case (locate-in original locator)
                          ((or lisp-mcp-error src:lisp-source-error) () nil))))
             (expected (expected-source-hash given original name node args)))
        (when (and expected (string/= expected (src:parsed-source-hash original)))
          (error 'bad-argument
                 :message (stale-hint original name node args
                                      :actual (src:parsed-source-hash original) :expected given)))))))

(defun item-path (item args)
  (or (arg-string item "path") (arg-string args "path")
      (error 'bad-argument :message "Missing path: give it on the item or the call")))

(defun item-where (item)
  "The item's where: :AFTER (default), :BEFORE, :FIRST or :LAST."
  (let ((where (arg-string item "where" "after")))
    (or (find where '(:after :before :first :last) :test #'string-equal)
        (error 'bad-argument :message (format nil "where ~S: use before, after, first or last" where)))))

(defun node-op-plan (op parsed node item)
  "Edit plan of the one-form OP on NODE of PARSED."
  (alexandria:switch (op :test #'string=)
    ("replace" (src:replace-node parsed node (require-arg item "code")))
    ("insert" (if (eq (item-where item) :before)
                  (src:insert-before parsed node (require-arg item "code"))
                  (src:insert-after parsed node (require-arg item "code"))))
    ("delete" (src:delete-node parsed node))
    (t (node-plan op parsed node item))))

(defun batch-move (batch file item)
  "op move: the form next to target_locator (where before / after), or first /
last inside it, in FILE or target_path."
  (let* ((target-path (arg-string item "target_path"))
         (target-file (if target-path (batch-entry batch target-path) file))
         (where (item-where item)))
    (unless (eq target-file file)
      (check-batch-hash target-file (arg-string item "target_expected_hash") item))
    (let* ((parsed (batch-file-current file))
           (target-parsed (batch-file-current target-file))
           (node (locate-in parsed (require-arg item "locator"))))
      (multiple-value-bind (target side)
          (if (member where '(:first :last))
              (call-with-locator target-parsed (require-arg item "target_locator")
                                 (lambda (l) (src:insertion-point target-parsed l where)))
              (values (locate-in target-parsed (require-arg item "target_locator")) where))
        (when (eq side :into)
          (error 'bad-argument :message "move into an empty list: insert the code there and delete the form instead"))
        (dolist (plan (src:move-node parsed node target-parsed target :where side))
          (batch-apply batch plan)))
      (format nil "move ~S ~A → ~S ~A" (arg-string item "locator") (batch-file-name file)
              (arg-string item "target_locator") (batch-file-name target-file)))))

(defun batch-sources (batch &optional (directory (state-root *state*)) name)
  "The parsed sources under DIRECTORY with BATCH's current texts in their
place, and the files it creates. Second value: true when BATCH has changed none.
#91: with NAME (upcased), only the files that may name it, the files with
package forms and BATCH's files."
  (let* ((all (if name
                  (loop for (path . s) in (index-scope directory)
                        when (or (mentions-p (summary-symbols s) name)
                                 (summary-package-text s)
                                 (gethash (namestring path) (batch-files batch)))
                          append (handler-case (list (cached-source path)) (error () '())))
                  (project-sources :directory directory)))
         (sources (mapcar (lambda (ps)
                            (let ((file (gethash (namestring (src:parsed-source-path ps)) (batch-files batch))))
                              (if file (batch-file-current file) ps)))
                          all))
         (created (loop for key in (reverse (batch-order batch))
                        for file = (gethash key (batch-files batch))
                        unless (batch-file-original file) collect (batch-file-current file))))
    (values (append sources created)
            (and (null created) (every #'eq all sources)))))

(defun batch-rename (batch item args)
  "op rename-symbol: everywhere it resolves in the repository of the item's
(or the call's) path, the root's without one (#82); or in the item's own
path only."
  (multiple-value-bind (package name) (symbol-args item)
    (let* ((scope-path (or (arg-string item "path") (arg-string args "path")))
           (directory (if scope-path
                          (project-directory (resolve-project-path scope-path :must-exist nil))
                          (state-root *state*))))
      (multiple-value-bind (sources unchanged) (batch-sources batch directory (string-upcase name))
        (let* ((path (arg-string item "path"))
               (scope (if path
                          (remove (batch-key path) sources
                                  :key (lambda (ps) (namestring (src:parsed-source-path ps))) :test-not #'string=)
                          sources))
               (model (if unchanged (project-model sources) (src:build-package-model sources)))
               (new-name (require-arg item "new_name"))
               (plans (src:rename-symbol model package name new-name :sources scope)))
          (dolist (plan plans) (batch-apply batch plan))
          (format nil "rename-symbol ~A::~A → ~A: ~:[no references~;~:*~D file~:P~]"
                  package name new-name (and plans (length plans))))))))

(defun batch-new-file (batch item args)
  "op new-file: a file the later items can edit; the code must read cleanly."
  (let* ((file (resolve-project-path (item-path item args) :must-exist nil))
         (key (namestring file))
         (code (require-arg item "code")))
    (when (or (gethash key (batch-files batch)) (probe-file file))
      (error 'bad-argument :message (format nil "~A exists; edit it instead" (relative-name file))))
    (src:read-edit-input code :min 0)
    (let ((text (if (or (zerop (length code)) (char= (char code (1- (length code))) #\Newline))
                    code
                    (format nil "~A~%" code))))
      (batch-add batch key (make-instance 'batch-file :name (relative-name file) :path file :original nil
                                                      :current (src:read-source text :path file)))
      (format nil "new-file ~A" (relative-name file)))))

(defun other-selector (node locator)
  "NODE's pattern unless LOCATOR already says it: the pattern itself, or
the shorthand \"defun foo\" of (defun foo ___). Else NIL."
  (let ((pattern (pattern-text node))
        (locator (string-trim " " locator)))
    (and pattern
         (string/= pattern locator)
         (not (string-equal pattern (format nil "(~A ___)" locator)))
         pattern)))

(defun run-item (batch op item args)
  "Plan ITEM (operation OP) on BATCH's current texts and apply it. → its line."
  (alexandria:switch (op :test #'string=)
    ("new-file" (batch-new-file batch item args))
    ("rename-symbol" (batch-rename batch item args))
    (t
     (let ((file (batch-entry batch (item-path item args)))
           (locator (arg-string item "locator")))
       (check-batch-hash file (arg-string item "expected_hash") item locator)
       (let ((parsed (batch-file-current file)))
         (alexandria:switch (op :test #'string=)
           ("move" (batch-move batch file item))
           ("repair"
            (let* ((index (arg-int item "index" 0))
                   (imbalance (nth index (src:parsed-source-imbalances parsed))))
              (unless imbalance
                (error 'bad-argument :message (format nil "~A has no imbalance ~D" (batch-file-name file) index)))
              (batch-apply batch (src:repair-parens parsed :imbalance imbalance))
              (format nil "repair ~A imbalance ~D" (batch-file-name file) index)))
           ("add-export"
            (batch-apply batch (src:add-export parsed (require-arg item "package") (require-arg item "symbol")))
            (format nil "add-export ~A ~A" (arg-string item "symbol") (batch-file-name file)))
           (t
            (let ((where (item-where item))
                  (locator (require-arg item "locator")))
              (if (and (string= op "insert") (member where '(:first :last)))
                  (multiple-value-bind (anchor side)
                      (call-with-locator parsed locator (lambda (l) (src:insertion-point parsed l where)))
                    (batch-apply batch (src:insert-at parsed anchor side (require-arg item "code")))
                    (format nil "insert ~S ~(~A~) ~A" locator where (batch-file-name file)))
                  (let ((node (locate-in parsed locator)))
                    (batch-apply batch (node-op-plan op parsed node item))
                    (format nil "~A ~S ~A~@[ = ~A~]" op locator (batch-file-name file) (other-selector node locator))))))))))))

(defun edit-items (args)
  "The edits argument as a list of JSON objects, or a BAD-ARGUMENT. #98: an
item key the item schema does not have is refused, before anything is read or
written, with its index (a dry_run inside an item was ignored, and the edit written)."
  (let* ((edits (arg args "edits"))
         (items (cond ((hash-table-p edits) (list edits))
                      ((stringp edits) nil)
                      ((vectorp edits) (coerce edits 'list))
                      ((listp edits) edits))))
    (unless (and items (every #'hash-table-p items))
      (error 'bad-argument :message "edits: give a list of {\"op\": …} objects, one per operation"))
    (loop for item in items
          for index from 0
          do (check-item-keys item index))
    items))

(defun item-op (item)
  (let ((op (substitute #\- #\_ (require-arg item "op"))))
    (or (find op *edit-ops* :test #'string-equal)
        (error 'bad-argument :message (format nil "Unknown op ~S; one of ~{~A~^, ~}" op *edit-ops*)))))

(defun item-failed (index op item condition)
  (error 'bad-argument
         :message (format nil "edits[~D]~@[ ~A~]~@[ ~S~]: ~A~&Nothing was written.~%"
                          index op (arg-string item "locator") condition)))

(defun changed-forms (file)
  "Top-level forms of FILE's new text that an item wrote into, or that its old
text lacks."
  (let ((old (make-hash-table :test #'equal)))
    (when (batch-file-original file)
      (dolist (form (src:parsed-source-forms (batch-file-original file)))
        (setf (gethash (src:node-text form) old) t)))
    (remove-if-not (lambda (form)
                     (let ((text (src:node-text form)))
                       (or (not (gethash text old)) (gethash text (batch-file-touched file)))))
                   (src:parsed-source-forms (batch-file-current file)))))

(defun write-batch-file (file dry-run)
  "Write FILE's new text atomically, or with DRY-RUN show it. → its result line
(and the diff when dry or verbose)."
  (let* ((original (batch-file-original file))
         (current (batch-file-current file))
         (name (batch-file-name file))
         (diff
           (if original
               (src:edit-result-diff
                (src:commit-plan (src:squash-plans (reverse (batch-file-plans file)))
                                 :dry-run dry-run :expected-hash (src:parsed-source-hash original)))
               (let ((text (src:source-string (src:parsed-source-text current))))
                 (unless dry-run
                   (ensure-directories-exist (batch-file-path file))
                   (handler-case (fs:write-text (batch-file-path file) text :atomic t :expected-hash :absent)
                     (fs:content-hash-mismatch ()
                       (error 'bad-argument :message (format nil "~A exists; edit it instead" name)))))
                 (src:unified-diff "" text :path name)))))
    (unless dry-run
      (forget-source (batch-file-path file)))
    (with-text (s)
      (format s "~:[Wrote~;Dry run, nothing written to~] ~A~:[~; (new)~]; new file hash ~A"
              dry-run name (null original) (src:parsed-source-hash current))
      (if (or *verbose* dry-run)
          (format s "~%~A" diff)
          (multiple-value-bind (added removed) (diff-line-counts diff)
            (format s " (+~D -~D lines)~%" added removed))))))

(defvar *edit-lock* (bt2:make-lock :name "lisp-mcp edit")
  "#90: tool calls run at once. An edit reads its files, plans and writes them
holding this lock, so two edits of one file both land: the second reads what
the first wrote. Compiling (compile=true) happens after, without it.")

(defun write-batch (batch args)
  "Write (with dry_run: show) every file BATCH changed. All of them are checked
against the disk first, so a stale file stops the call before any write; each
write is atomic, but a failure between two files' writes leaves the first.
→ the result text, and the files to compile (compile=true) once written."
  (let ((files (loop for key in (reverse (batch-order batch))
                     for file = (gethash key (batch-files batch))
                     when (or (null (batch-file-original file)) (batch-file-plans file)) collect file))
        (dry-run (arg-bool args "dry_run"))
        (written '()))
    (unless dry-run
      (dolist (file files)
        (let ((original (batch-file-original file))
              (path (batch-file-path file)))
          (cond ((null original)
                 (when (probe-file path)
                   (error 'bad-argument :message (format nil "~A exists; edit it instead. Nothing was written.~%"
                                                         (batch-file-name file)))))
                ((not (equal (and (probe-file path)
                                  (src:text-hash (alexandria:read-file-into-string path :external-format :utf-8)))
                             (src:parsed-source-hash original)))
                 (error 'bad-argument :message (format nil "~A changed on disk during the call. Nothing was written; retry.~%"
                                                       (batch-file-name file))))))))
    (values (with-text (s)
              (handler-bind ((src:stale-source
                               (lambda (c)
                                 (declare (ignore c))
                                 (error 'bad-argument
                                        :message (format nil "A file changed on disk while the call wrote it.~@[ Written: ~{~A~^, ~}.~]~%"
                                                         (reverse written))))))
                (dolist (file files)
                  (write-string (write-batch-file file dry-run) s)
                  (push (batch-file-name file) written))))
            (and (not dry-run) (arg-bool args "compile") files))))

(defun edit-scope-file (items args)
  "The file of the first of ITEMS that names one, as a pathname, or NIL: its
repository is where the edit learns indentation (#82)."
  (loop for item in items
        for path = (or (arg-string item "path") (arg-string args "path"))
        when path
          return (ignore-errors (resolve-project-path path :must-exist nil))))

(defun run-edits (args)
  "The edit tool: ARGS's edits in order on in-memory texts, each verified, then
every changed file written; one failure writes nothing. Edits run one at a
time (*EDIT-LOCK*); compile=true compiles after the lock is let go."
  (multiple-value-bind (text compile-files)
      (bt2:with-lock-held (*edit-lock*)
        (let* ((items (edit-items args))
               (batch (make-edit-batch))
               (ops (loop for item in items
                          for i from 0
                          collect (handler-bind ((error (lambda (c) (item-failed i nil item c))))
                                    (item-op item))))
               (lines (flet ((run ()
                               (loop for item in items
                                     for op in ops
                                     for i from 0
                                     collect (handler-bind ((error (lambda (c) (item-failed i op item c))))
                                               (format nil "~D ~A" i (run-item batch op item args))))))
                        (if (every (lambda (op) (string= op "new-file")) ops)
                            (run)
                            (indented-for-project #'run (edit-scope-file items args))))))
          (multiple-value-bind (written compile-files) (write-batch batch args)
            (values (format nil "~{~A~%~}~A" lines written) compile-files))))
    (with-text (s)
      (write-string text s)
      (dolist (file compile-files)
        (write-string (compile-forms (changed-forms file) (batch-file-current file) args) s)))))

(defparameter +edit-item+
  (input-schema (list "op" "string" nil :required t :enum *edit-ops*)
                '("path" "string" nil) '("locator" "string" nil) '("code" "string" nil)
                '("where" "string" nil :enum ("before" "after" "first" "last"))
                '("head" "string" "wrap")
                '("direction" "string" "slurp, barf" :enum ("forward" "backward"))
                '("target_locator" "string" "move") '("target_path" "string" "move")
                '("target_expected_hash" "string" "move")
                '("index" "integer" "repair: imbalance")
                '("symbol" "string" nil) '("package" "string" nil)
                '("new_name" "string" "rename-symbol")
                '("expected_hash" "string" nil)))

(defparameter *edit-call-keys* '("dry_run" "compile" "connection" "verbose" "timeout" "edits")
  "#98: arguments of the edit call itself, which an item does not take.")

(defun check-item-keys (item index)
  "#98: signal BAD-ARGUMENT for the first key of ITEM (edits[INDEX]) that is not
an item argument (or one of its spellings, ARG-NAME-VARIANTS)."
  (flet ((spelled (names)
           (loop for name in names append (arg-name-variants name))))
    (let* ((names (sort (alexandria:hash-table-keys (gethash "properties" +edit-item+)) #'string<))
           (known (spelled names))
           (call (spelled *edit-call-keys*)))
      (loop for key being the hash-keys of item
            unless (member key known :test #'string=)
              do (error 'bad-argument
                        :message (if (member key call :test #'string=)
                                     (format nil "edits[~D]: ~A belongs to the edit call (next to edits), not inside an item. Nothing was written.~%"
                                             index key)
                                     (format nil "edits[~D]: unknown key ~A. An item takes ~{~A~^, ~}. Nothing was written.~%"
                                             index key names)))))))

(define-tool "edit"
    (args :description "Edit .lisp files: a list of ops, run in order, verified, written all or nothing."
          :kind :write)
    (input-schema '("path" "string" nil)
                  (list "edits" "array" nil :required t :items +edit-item+)
                  +dry-run+ +compile+ +edit-connection+)
  (run-edits args))
