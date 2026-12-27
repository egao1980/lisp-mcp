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
                 (bad-argument "~A" (stale-hint parsed name node args
                                                :kind "whole-file sha256" :actual actual :expected hash)))
               (src:text-hash (alexandria:read-file-into-string path :external-format :utf-8)))))
          (t (bad-argument "expected_hash ~S is not a file hash. Pass the 16-hex-digit hash from source-read, or the whole-file sha256:<64 hex> digest from read; re-read ~A for either.~%"
                           given name)))))

(defun readtable-form-text (parsed offset)
  "Text of a form that gives, in an image, the readtable the file of PARSED has
selected at OFFSET (#201), or NIL for the standard one. It evaluates the
selecting form alone, so macro characters set by another top-level form are
missing, and the image's own readtable stays as it is."
  (let ((form (src:readtable-declaration-at parsed offset)))
    (when form
      (let ((forms (if (string-equal (or (src:node-head-name form) "") "EVAL-WHEN")
                       ;; below a LET only :EXECUTE would run
                       (cddr (src:node-forms form))
                       (list form))))
        (format nil "(cl:let ((cl:*readtable* cl:*readtable*)) ~{~A~%~} cl:*readtable*)"
                (mapcar #'src:node-text forms))))))

(defun compile-node (conn parsed node)
  "Compile NODE of PARSED in the image of CONN, in the package and with the
readtable in effect there. -> what REPL-COMPILE-STRING returns."
  (let ((start (src:node-start node)))
    (repl:repl-compile-string conn (src:node-text node)
                              :package (src:package-at parsed start)
                              :readtable (readtable-form-text parsed start)
                              :filename (namestring (src:parsed-source-path parsed))
                              :position start)))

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
                    (let ((compiled (compile-node c parsed form)))
                      (write-string (render-compile compiled :label (format nil "compiled ~A" (path-string form))) s)
                      (when (typep compiled 'repl:debugger-state) (return)))))))
        ((or no-connection unknown-connection) (e)
          (format nil "compile skipped: ~A~%" e)))))

(defun indented-for-project (function &optional pathname)
  "Call FUNCTION with indentation prepared from the image and the macros of
PATHNAME's repository (the root's without PATHNAME; #82). Second value: NIL, or
why macros may be missing (#213)."
  (let ((missing (ensure-project-indentation pathname)))
    (values (funcall function) missing)))

(defun backward-p (args)
  (string-equal (arg-string args "direction" "forward") "backward"))

;;; A batch keeps each file's text as the items so far left it.

;;; #158: an edit op is one DEFINE-EDIT-OP form: its name, scope, the item
;;; keys it takes and its planner. The op enum, the per-key notes of the item
;;; schema and the key check come from this registry.

(defstruct (edit-op (:constructor make-edit-op (name scope arguments function)))
  (name "" :type string :read-only t)
  (scope :node :type (member :batch :file :node) :read-only t)
  (arguments '() :type list :read-only t)
  (function #'identity :type function :read-only t))

(defvar *edit-op-registry* '()
  "EDIT-OPs in definition order: the order of the op enum.")

(defun register-edit-op (op)
  (let ((old (position (edit-op-name op) *edit-op-registry* :key #'edit-op-name :test #'string=)))
    (if old
        (setf (nth old *edit-op-registry*) op)
        (setf *edit-op-registry* (append *edit-op-registry* (list op))))
    op))

(defmacro define-edit-op (name (&key (scope :node) arguments) lambda-list &body body)
  "Define edit op NAME. SCOPE says what its planner (LAMBDA-LIST, BODY) gets:
:BATCH (batch item args) and returns its result line; :FILE (batch file item),
called once the item's path is read and its expected_hash checked, returns its
result line; :NODE (parsed node item), NODE at the item's locator, returns an
edit plan. ARGUMENTS: the item keys the op takes besides op, and besides path
and expected_hash (:FILE, :NODE) and locator (:NODE)."
  `(register-edit-op
    (make-edit-op ,name ,scope
                  ',(append (ecase scope
                              (:batch '())
                              (:file '("path" "expected_hash"))
                              (:node '("path" "expected_hash" "locator")))
                            arguments)
                  (lambda ,lambda-list ,@body))))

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
        (bad-argument "~A is created by this call: it has no expected_hash" name))
      (let* ((node (and locator
                        ;; an earlier item may have made the form: no hint then
                        (handler-case (locate-in original locator)
                          ((or lisp-mcp-error src:lisp-source-error) () nil))))
             (expected (expected-source-hash given original name node args)))
        (when (and expected (string/= expected (src:parsed-source-hash original)))
          (bad-argument "~A" (stale-hint original name node args
                                         :actual (src:parsed-source-hash original) :expected given)))))))

(defun item-path (item args)
  (or (arg-string item "path") (arg-string args "path")
      (bad-argument "Missing path: give it on the item or the call")))

(defun item-where (item)
  "The item's where: :AFTER (default), :BEFORE, :FIRST or :LAST."
  (let ((where (arg-string item "where" "after")))
    (or (find where '(:after :before :first :last) :test #'string-equal)
        (bad-argument "where ~S: use before, after, first or last" where))))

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
          (bad-argument "move into an empty list: insert the code there and delete the form instead"))
        (dolist (plan (src:move-node parsed node target-parsed target :where side))
          (batch-apply batch plan)))
      (format nil "move ~S ~A → ~S ~A" (arg-string item "locator") (batch-file-name file)
              (arg-string item "target_locator") (batch-file-name target-file)))))

(defun repository-entries (directory nested)
  "#213: the index entries of all files under DIRECTORY (NESTED as for
PROJECT-FILES), for a change that must not miss one: a BAD-ARGUMENT when the
index does not have them in three quarters of *SEARCH-SECONDS*."
  (multiple-value-bind (done running) (await-index directory (* 3/4 *search-seconds*) :nested nested)
    (cond ((null done)
           (bad-argument "Not all files are known yet: ~A. Nothing was written; call again." (build-note running)))
          ((plusp (build-left done))
           (bad-argument "Not all files could be read: ~A. Nothing was written." (build-stopped done)))
          (t (build-entries done)))))

(defun batch-sources (batch &optional (directory (state-root *state*)) name (nested t))
  "The parsed sources under DIRECTORY with BATCH's current texts in their
place, and the files it creates. Second value: true when BATCH has changed none.
#91: with NAME (upcased), only the files that may name it, the files with
package forms and BATCH's files. #213: NESTED NIL, without the repositories
below DIRECTORY."
  (let* ((all (if name
                  (loop for (path . s) in (repository-entries directory nested)
                        when (or (mentions-p (summary-symbols s) name)
                                 (summary-package-text s)
                                 (gethash (namestring path) (batch-files batch)))
                          append (handler-case (list (cached-source path)) (error () '())))
                  (project-sources :directory directory :nested nested)))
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
      (multiple-value-bind (sources unchanged) (batch-sources batch directory (string-upcase name) (null scope-path))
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
      (bad-argument "~A exists; edit it instead" (relative-name file)))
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

(defun apply-node-op (batch file item name planner)
  "Apply PLANNER's plan (parsed node item) for the form at ITEM's locator in
FILE's current text. → the result line of op NAME."
  (let* ((parsed (batch-file-current file))
         (locator (require-arg item "locator"))
         (node (locate-in parsed locator)))
    (batch-apply batch (funcall planner parsed node item))
    (format nil "~A ~S ~A~@[ = ~A~]" name locator (batch-file-name file) (other-selector node locator))))

(define-edit-op "replace" (:arguments ("code")) (parsed node item)
  (src:replace-node parsed node (require-arg item "code")))

(define-edit-op "insert" (:scope :file :arguments ("locator" "code" "where")) (batch file item)
  (let ((where (item-where item)))
    (if (member where '(:first :last))
        (let ((parsed (batch-file-current file))
              (locator (require-arg item "locator")))
          (multiple-value-bind (anchor side)
              (call-with-locator parsed locator (lambda (l) (src:insertion-point parsed l where)))
            (batch-apply batch (src:insert-at parsed anchor side (require-arg item "code")))
            (format nil "insert ~S ~(~A~) ~A" locator where (batch-file-name file))))
        (apply-node-op batch file item "insert"
                       (lambda (parsed node item)
                         (if (eq where :before)
                             (src:insert-before parsed node (require-arg item "code"))
                             (src:insert-after parsed node (require-arg item "code"))))))))

(define-edit-op "delete" () (parsed node item)
  (declare (ignore item))
  (src:delete-node parsed node))

(define-edit-op "wrap" (:arguments ("head")) (parsed node item)
  (src:wrap-node parsed node (let ((h (arg-string item "head"))) (and h (plusp (length h)) h))))

(define-edit-op "splice" () (parsed node item)
  (declare (ignore item))
  (src:splice-node parsed node))

(define-edit-op "raise" () (parsed node item)
  (declare (ignore item))
  (src:raise-node parsed node))

(define-edit-op "slurp" (:arguments ("direction")) (parsed node item)
  (if (backward-p item) (src:slurp-backward parsed node) (src:slurp-forward parsed node)))

(define-edit-op "barf" (:arguments ("direction")) (parsed node item)
  (if (backward-p item) (src:barf-backward parsed node) (src:barf-forward parsed node)))

(define-edit-op "transpose" () (parsed node item)
  (declare (ignore item))
  (src:transpose-nodes parsed node))

(define-edit-op "move" (:scope :file
                        :arguments ("locator" "target_locator" "target_path" "target_expected_hash" "where"))
    (batch file item)
  (batch-move batch file item))

(define-edit-op "repair" (:scope :file :arguments ("index")) (batch file item)
  (let* ((index (arg-int item "index" 0))
         (imbalance (nth index (src:parsed-source-imbalances (batch-file-current file)))))
    (unless imbalance
      (bad-argument "~A has no imbalance ~D" (batch-file-name file) index))
    (batch-apply batch (src:repair-parens (batch-file-current file) :imbalance imbalance))
    (format nil "repair ~A imbalance ~D" (batch-file-name file) index)))

(define-edit-op "rename-symbol" (:scope :batch :arguments ("path" "symbol" "package" "new_name"))
    (batch item args)
  (batch-rename batch item args))

(define-edit-op "add-export" (:scope :file :arguments ("package" "symbol")) (batch file item)
  (batch-apply batch (src:add-export (batch-file-current file) (require-arg item "package")
                                     (require-arg item "symbol")))
  (format nil "add-export ~A ~A" (arg-string item "symbol") (batch-file-name file)))

(define-edit-op "new-file" (:scope :batch :arguments ("path" "code")) (batch item args)
  (batch-new-file batch item args))

(defun run-item (batch op item args)
  "Plan ITEM (the EDIT-OP OP) on BATCH's current texts and apply it. → its line."
  (let ((function (edit-op-function op)))
    (ecase (edit-op-scope op)
      (:batch (funcall function batch item args))
      ((:file :node)
       (let ((file (batch-entry batch (item-path item args))))
         (check-batch-hash file (arg-string item "expected_hash") item (arg-string item "locator"))
         (if (eq (edit-op-scope op) :file)
             (funcall function batch file item)
             (apply-node-op batch file item (edit-op-name op) function)))))))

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
      (bad-argument "edits: give a list of {\"op\": …} objects, one per operation"))
    (loop for item in items
          for index from 0
          do (check-item-keys item index))
    items))

(defun item-op (item)
  "ITEM's EDIT-OP, its keys checked against the op's (#158)."
  (let* ((name (substitute #\- #\_ (require-arg item "op")))
         (op (or (find name *edit-op-registry* :key #'edit-op-name :test #'string-equal)
                 (bad-argument "Unknown op ~S; one of ~{~A~^, ~}" name
                               (mapcar #'edit-op-name *edit-op-registry*)))))
    (check-op-keys op item)
    op))

(defun item-failed (index op item condition)
  (bad-argument "edits[~D]~@[ ~A~]~@[ ~S~]: ~A~&Nothing was written.~%"
                index (and op (edit-op-name op)) (arg-string item "locator") condition))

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
                       (bad-argument "~A exists; edit it instead" name))))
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
                   (bad-argument "~A exists; edit it instead. Nothing was written.~%" (batch-file-name file))))
                ((not (equal (and (probe-file path)
                                  (src:text-hash (alexandria:read-file-into-string path :external-format :utf-8)))
                             (src:parsed-source-hash original)))
                 (bad-argument "~A changed on disk during the call. Nothing was written; retry.~%" (batch-file-name file)))))))
    (values (with-text (s)
              (handler-bind ((src:stale-source
                               (lambda (c)
                                 (declare (ignore c))
                                 (bad-argument "A file changed on disk while the call wrote it.~@[ Written: ~{~A~^, ~}.~]~%"
                                               (reverse written)))))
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
                                    (item-op item)))))
          (multiple-value-bind (lines missing)
              (flet ((run ()
                       (loop for item in items
                             for op in ops
                             for i from 0
                             collect (handler-bind ((error (lambda (c) (item-failed i op item c))))
                                       (format nil "~D ~A" i (run-item batch op item args))))))
                (if (every (lambda (op) (string= (edit-op-name op) "new-file")) ops)
                    (run)
                    (indented-for-project #'run (edit-scope-file items args))))
            (multiple-value-bind (written compile-files) (write-batch batch args)
              (values (format nil "~{~A~%~}~A~@[Note: ~A; calls of macros defined in other files may be indented like function calls.~%~]"
                              lines written missing)
                      compile-files)))))
    (with-text (s)
      (write-string text s)
      (dolist (file compile-files)
        (write-string (compile-forms (changed-forms file) (batch-file-current file) args) s)))))

(defparameter +edit-arguments+
  '(("path" "string") ("locator" "string") ("code" "string")
    ("where" "string" :enum ("before" "after" "first" "last"))
    ("head" "string")
    ("direction" "string" :enum ("forward" "backward"))
    ("target_locator" "string") ("target_path" "string") ("target_expected_hash" "string")
    ("index" "integer" :note "imbalance")
    ("symbol" "string") ("package" "string") ("new_name" "string")
    ("expected_hash" "string"))
  "Item keys besides op: (name type &key enum note), in schema order.")

(defun ops-taking (key)
  "Names of the edit ops whose items take KEY."
  (loop for op in *edit-op-registry*
        when (member key (edit-op-arguments op) :test #'string=)
          collect (edit-op-name op)))

(defun edit-item-schema ()
  "The schema of one edit item, from the op registry: a key only one op takes
names that op, and its note (the tools/list budget leaves no room for more)."
  (apply #'input-schema
         (list "op" "string" nil :required t :enum (mapcar #'edit-op-name *edit-op-registry*))
         (loop for (name type . options) in +edit-arguments+
               for ops = (ops-taking name)
               collect (destructuring-bind (&key enum note) options
                         (list name type
                               (and (= (length ops) 1)
                                    (format nil "~A~@[: ~A~]" (first ops) note))
                               :enum enum)))))

(defparameter +edit-item+ (edit-item-schema))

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
              do (if (member key call :test #'string=)
                     (bad-argument "edits[~D]: ~A belongs to the edit call (next to edits), not inside an item. Nothing was written.~%"
                                   index key)
                     (bad-argument "edits[~D]: unknown key ~A. An item takes ~{~A~^, ~}. Nothing was written.~%"
                                   index key names))))))

(defun check-op-keys (op item)
  "#158: signal BAD-ARGUMENT for the first key of ITEM that OP does not take,
naming the ops that take it. Keys go by any of their spellings (ARG-NAME-VARIANTS)."
  (let ((takes (cons "op" (edit-op-arguments op))))
    (loop for key being the hash-keys of item
          for name = (find-if (lambda (n) (member key (arg-name-variants n) :test #'string=))
                              (mapcar #'first +edit-arguments+))
          when (and name (not (member name takes :test #'string=)))
            do (bad-argument "~A belongs to ~{~A~^, ~}, not ~A. ~A takes ~{~A~^, ~}."
                             key (ops-taking name) (edit-op-name op) (edit-op-name op) (rest takes)))))

(define-tool "edit"
    (args :description "Edit .lisp files: a list of ops, run in order, verified, written all or nothing."
          :kind :write :group :edit :verbose t)
    (input-schema '("path" "string" nil)
                  (list "edits" "array" nil :required t :items +edit-item+)
                  +dry-run+ +compile+ +edit-connection+)
  (run-edits args))
