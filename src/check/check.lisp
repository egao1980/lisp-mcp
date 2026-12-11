(in-package #:lisp-mcp/check)

;;; lisp-check check  [--rules R,R|none] [--json] PATH...
;;; lisp-check format [--check | --write] [--json] PATH...
;;;
;;; PATH: a file, or a directory searched for .lisp and .asd files (hidden
;;; directories, .cl-repository and .qlot skipped). Output is one line per
;;; finding, FILE:LINE:COLUMN: SEVERITY: MESSAGE [RULE] (LINE and COLUMN from
;;; 1), or with --json one JSON document on stdout. Exit status: 0 clean, 1
;;; findings (check) or files not formatted (format --check), 2 a usage error.

(define-condition usage-error (error)
  ((message :initarg :message :reader usage-error-message))
  (:report (lambda (c s) (write-string (usage-error-message c) s)))
  (:documentation "A bad command line: RUN prints it with the usage and exits 2."))

(defun usage-error (control &rest args)
  "Signal a USAGE-ERROR with the message CONTROL / ARGS make."
  (error 'usage-error :message (apply #'format nil control args)))

(defparameter *usage*
  "Usage: lisp-check check [--rules R,R|none] [--json] PATH...
       lisp-check format [--check | --write] [--diff] [--json] PATH...
PATH is a file or a directory (its .lisp and .asd files). format checks by
default; --write saves, --diff prints what would change.
Exit status: 0 clean, 1 findings or unformatted files, 2 usage error.")

;;; Files

(defparameter *skipped-directories* '(".cl-repository" ".qlot")
  "Directory names never searched (besides hidden ones).")

(defun skipped-directory-p (directory)
  (let ((name (car (last (pathname-directory directory)))))
    (and (stringp name)
         (or (and (plusp (length name)) (char= #\. (char name 0)))
             (member name *skipped-directories* :test #'string=)))))

(defun lisp-file-p (path)
  (member (pathname-type path) '("lisp" "asd") :test #'equal))

(defun source-files (paths)
  "The files PATHS name: each file as given, each directory's .lisp and .asd
files below it, sorted. A path that does not exist is a USAGE-ERROR."
  (let ((files '()))
    (dolist (path paths)
      (let ((directory (uiop:directory-exists-p path)))
        (cond (directory
               (uiop:collect-sub*directories
                directory
                (constantly t)
                (lambda (d) (or (equal d directory) (not (skipped-directory-p d))))
                (lambda (d)
                  (dolist (f (uiop:directory-files d))
                    (when (lisp-file-p f) (push f files))))))
              ((uiop:file-exists-p path) (push (uiop:file-exists-p path) files))
              (t (usage-error "No such file or directory: ~A" path)))))
    (sort (remove-duplicates files :test #'equal) #'string< :key #'namestring)))

(defun display-name (file)
  "FILE (a pathname or native namestring) relative to the current directory
when it is below it."
  (let ((file (if (stringp file) (uiop:parse-native-namestring file) file))
        (here (uiop:getcwd)))
    (uiop:native-namestring (or (uiop:subpathp file here) file))))

;;; Findings

(defstruct (finding (:constructor make-finding (file line column severity rule message)))
  file line column severity rule message)

(defun position-finding (file text offset severity rule message)
  (multiple-value-bind (line column) (src:offset-line-column text offset)
    (make-finding file line (1+ column) severity rule (substitute #\Space #\Newline message))))

(defun read-file-or-finding (file)
  "→ (values parsed NIL), or (values NIL finding) when FILE cannot be read."
  (handler-case (values (src:read-source-file file) nil)
    (error (e)
      (values nil (make-finding (display-name file) 1 1 :error "read"
                                (substitute #\Space #\Newline (princ-to-string e)))))))

(defun lint-rules (spec)
  "The lint rules a --rules SPEC names: NIL → all, \"none\" → none."
  (cond ((null spec) src:*lint-rules*)
        ((string-equal spec "none") '())
        (t (loop for part in (uiop:split-string spec :separator ",")
                 for name = (string-trim " " part)
                 for rule = (find name src:*lint-rules* :key #'symbol-name :test #'string-equal)
                 unless rule
                   do (usage-error "Unknown rule ~A (rules: ~{~(~A~)~^, ~})" name src:*lint-rules*)
                 collect rule))))

(defun file-findings (parsed rules model)
  (let ((name (display-name (src:parsed-source-path parsed)))
        (text (src:parsed-source-text parsed)))
    (append
     (loop for i in (src:parsed-source-imbalances parsed)
           collect (position-finding name text (src:imbalance-form-start i) :error
                                     (format nil "imbalance-~(~A~)" (src:imbalance-kind i))
                                     (format nil "~A (x~D~@[, fix at offset ~D~])" (src:imbalance-message i)
                                             (src:imbalance-count i) (src:imbalance-fix-position i))))
     (loop for d in (sort (append (copy-list (src:parsed-source-diagnostics parsed))
                                  (and rules (src:lint parsed :rules rules :model model)))
                          #'< :key #'src:diagnostic-start)
           collect (position-finding name text (src:diagnostic-start d) (src:diagnostic-severity d)
                                     (string-downcase (src:diagnostic-kind d)) (src:diagnostic-message d))))))

(defun check-files (files &key (rules src:*lint-rules*))
  "Reader problems, imbalances and RULES' lint findings of FILES. Lint sees
the packages of all FILES (one model), as source-check sees a project's."
  (let ((parsed '()) (findings '()))
    (dolist (file files)
      (multiple-value-bind (p finding) (read-file-or-finding file)
        (if p (push p parsed) (push finding findings))))
    (setf parsed (nreverse parsed))
    (let ((model (and rules parsed (src:build-package-model parsed))))
      (append (nreverse findings)
              (loop for p in parsed append (file-findings p rules model))))))

;;; Formatting: every top-level form re-indented as the edit tool does

(defun format-source (text)
  "TEXT with each top-level form re-indented (SRC:INDENT-CODE at its column);
comments and the text between forms are kept. NIL when TEXT has reader
problems (it is not touched). Uses the current SRC:*INDENTATION*."
  (let ((parsed (src:read-source text)))
    (when (src:parsed-source-clean-p parsed)
      (let ((pos 0))
        (with-output-to-string (out)
          (dolist (node (src:parsed-source-forms parsed))
            (let ((column (nth-value 1 (src:offset-line-column (src:parsed-source-text parsed)
                                                               (src:node-start node)))))
              (write-string text out :start pos :end (src:node-start node))
              (write-string (src:indent-code (src:node-text node) :column column :input-column column) out)
              (setf pos (src:node-end node))))
          (write-string text out :start pos))))))

(defun read-text (file)
  (alexandria:read-file-into-string file :external-format :utf-8))

(defun format-files (files &key write)
  "Re-indent FILES; with WRITE save the ones that change (atomically, with
cl-stack-pathlib). Indentation is the standard table plus what FILES' own
macros say (SRC:LEARN-INDENTATION).
→ (values changed unformattable): CHANGED a list of (file old-text new-text)
for the files that differ (written with WRITE), UNFORMATTABLE (file . reason)
for files with reader problems, left alone."
  (let ((parsed '()) (bad '()))
    (dolist (file files)
      (multiple-value-bind (p finding) (read-file-or-finding file)
        (cond ((null p) (push (cons file (finding-message finding)) bad))
              ((not (src:parsed-source-clean-p p)) (push (cons file "reader problems; run check") bad))
              (t (push p parsed)))))
    (setf parsed (nreverse parsed))
    (let ((src:*indentation* (make-hash-table :test #'equal))
          (changed '()))
      (src:reset-indentation)
      (src:learn-indentation parsed)
      (dolist (p parsed)
        (let* ((file (src:parsed-source-path p))
               (text (src:source-string (src:parsed-source-text p)))
               (new (format-source text)))
          (unless (string= text new)
            (push (list file text new) changed)
            (when write
              (cl-stack-pathlib:write-text file new :atomic t)))))
      (values (nreverse changed) (nreverse bad)))))

(defun unified-diff (old new name)
  "Unified diff OLD → NEW (diff-protocol's text engine), headed a/NAME b/NAME."
  (with-output-to-string (out)
    (format out "--- a/~A~%+++ b/~A~%" name name)
    (diff-protocol:render-diff (diff-protocol:compute-diff (diff-protocol:find-diff-engine :text)
                                                           old new :context 2)
                               :unified out)))

;;; Output

(defun json-map (&rest kvs)
  (alexandria:plist-hash-table kvs :test #'equal))

(defun finding-json (f)
  (json-map "file" (finding-file f) "line" (finding-line f) "column" (finding-column f)
            "severity" (string-downcase (finding-severity f)) "rule" (finding-rule f)
            "message" (finding-message f)))

(defun print-finding (f stream)
  (format stream "~A:~D:~D: ~(~A~): ~A [~A]~%" (finding-file f) (finding-line f) (finding-column f)
          (finding-severity f) (finding-message f) (finding-rule f)))

;;; Command line

(defun parse-arguments (args flags options)
  "→ (values plist paths). FLAGS take no value, OPTIONS one; both are
strings such as \"--json\". Anything else starting with -- is a USAGE-ERROR."
  (let ((plist '()) (paths '()))
    (loop while args
          do (let ((a (pop args)))
               (cond ((member a flags :test #'string=)
                      (setf (getf plist (intern (string-upcase (subseq a 2)) :keyword)) t))
                     ((member a options :test #'string=)
                      (unless args (usage-error "~A needs a value" a))
                      (setf (getf plist (intern (string-upcase (subseq a 2)) :keyword)) (pop args)))
                     ((and (> (length a) 1) (char= #\- (char a 0)))
                      (usage-error "Unknown option ~A" a))
                     (t (push a paths)))))
    (unless paths (usage-error "No PATH given"))
    (values plist (nreverse paths))))

(defun run-check (args output)
  (multiple-value-bind (opts paths) (parse-arguments args '("--json") '("--rules"))
    (let* ((rules (lint-rules (getf opts :rules)))
           (files (source-files paths))
           (findings (check-files files :rules rules)))
      (if (getf opts :json)
          (write-line (json-protocol:encode
                       (json-map "files" (length files)
                                 "findings" (map 'vector #'finding-json findings)))
                      output)
          (progn
            (dolist (f findings) (print-finding f output))
            (format output "~D file~:P checked, ~D finding~:P~%" (length files) (length findings))))
      (if findings 1 0))))

(defun run-format (args output)
  (multiple-value-bind (opts paths) (parse-arguments args '("--json" "--check" "--write" "--diff") '())
    (when (and (getf opts :check) (getf opts :write))
      (usage-error "Give --check or --write, not both"))
    (let ((files (source-files paths))
          (write (getf opts :write)))
      (multiple-value-bind (changed bad) (format-files files :write write)
        (if (getf opts :json)
            (write-line (json-protocol:encode
                         (json-map "files" (length files)
                                   (if write "written" "unformatted")
                                   (map 'vector (lambda (c) (display-name (first c))) changed)
                                   "skipped" (map 'vector (lambda (b) (json-map "file" (display-name (car b))
                                                                                "reason" (cdr b)))
                                                  bad)))
                        output)
            (progn
              (dolist (c changed)
                (format output "~A: ~:[not formatted~;reformatted~]~%" (display-name (first c)) write)
                (when (getf opts :diff)
                  (write-string (unified-diff (second c) (third c) (display-name (first c))) output)))
              (dolist (b bad)
                (format output "~A: skipped: ~A~%" (display-name (car b)) (cdr b)))
              (format output "~D file~:P, ~D ~:[to reformat~;reformatted~]~@[, ~D skipped~]~%"
                      (length files) (length changed) write (and bad (length bad)))))
        (cond (bad 1)
              ((and changed (not write)) 1)
              (t 0))))))

(defun run (args &key (output *standard-output*) (error-output *error-output*))
  "Run the lisp-check command line ARGS (strings). → the exit status."
  (handler-case
      (let ((command (first args)))
        (cond ((member command '("check") :test #'equal) (run-check (rest args) output))
              ((member command '("format") :test #'equal) (run-format (rest args) output))
              ((member command '("-h" "--help" "help") :test #'equal)
               (write-line *usage* output) 0)
              (t (usage-error "~:[No command~;~:*Unknown command ~A~]: give check or format" command))))
    (usage-error (e)
      (format error-output "lisp-check: ~A~%~A~%" e *usage*)
      2)))

(defun main (&key (args (uiop:command-line-arguments)))
  "Entry point: RUN ARGS, then exit with its status."
  (uiop:quit (run args)))
