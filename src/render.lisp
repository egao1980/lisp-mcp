(in-package #:lisp-mcp)

;;; Compact text renderings for tool results.

(defmacro with-text ((stream) &body body)
  `(with-output-to-string (,stream) ,@body))

(defun position-string (parsed offset)
  (multiple-value-bind (line col) (src:offset-line-column (src:parsed-source-text parsed) offset)
    (format nil "~D:~D" line col)))

(defun path-string (node)
  "NODE's locator: path:… for a form, comment:L for a comment block."
  (if (src:comment-block-p node)
      (format nil "comment:~D" (src:offset-line-column (src:node-source node) (src:node-start node)))
      (format nil "path:~{~D~^.~}" (src:node-path node))))

(defun pattern-text (node)
  "NODE's shortest pattern, as parse-locator takes it back, or NIL."
  (src:node-selector node))

(defun located-string (node)
  "NODE's pattern, PATH-STRING and the #+/#- prefix it sits under, if any."
  (format nil "~@[~A  ~]~A~@[  under ~A~]" (pattern-text node) (path-string node) (src:feature-prefix node)))

(defun path-and-selector (node kind name)
  "PATH-STRING of NODE, then its pattern unless the outline line already
says it: (KIND NAME ___), (KIND NAME) or (KIND ___), NAME maybe :NAME,
#:NAME or \"NAME\"."
  (let ((pattern (pattern-text node)))
    (format nil "~A~@[ ~A~]" (path-string node)
            (and pattern
                 (notany (lambda (said) (string-equal pattern said))
                         (cons (format nil "(~A ___)" kind)
                               (loop for n in (list name (format nil ":~A" name) (format nil "#:~A" name)
                                                    (format nil "~S" (princ-to-string name)))
                                     collect (format nil "(~A ~A ___)" kind n)
                                     collect (format nil "(~A ~A)" kind n))))
                 pattern))))

(defun render-diagnostics (parsed name &key (lint '()))
  (with-text (s)
    (let ((diags (append (src:parsed-source-diagnostics parsed) lint))
          (imbalances (src:parsed-source-imbalances parsed)))
      (if (and (null diags) (null imbalances))
          (format s "~A: clean (~D top-level forms, hash ~A)~%" name
                  (length (src:parsed-source-forms parsed)) (src:parsed-source-hash parsed))
          (progn
            (dolist (i imbalances)
              (format s "~A:~A: imbalance ~(~A~) x~D (~(~A~) confidence): ~A~@[; suggested fix at ~A~]~%"
                      name (position-string parsed (src:imbalance-form-start i))
                      (src:imbalance-kind i) (src:imbalance-count i) (src:imbalance-confidence i)
                      (src:imbalance-message i)
                      (and (src:imbalance-fix-position i)
                           (position-string parsed (src:imbalance-fix-position i)))))
            (dolist (d (sort (copy-list diags) #'< :key #'src:diagnostic-start))
              (format s "~A:~A: ~(~A~) ~(~A~): ~A~%" name (position-string parsed (src:diagnostic-start d))
                      (src:diagnostic-severity d) (src:diagnostic-kind d)
                      (substitute #\Space #\Newline (src:diagnostic-message d))))
            (when imbalances
              (format s "Use edit with op repair to apply a suggested fix; forms marked recovered refuse other edits.~%")))))))

(defun comment-block-title (block)
  "The first line of comment block BLOCK, cut at 60 characters."
  (let* ((text (src:node-text block))
         (line (string-trim " " (subseq text 0 (or (position #\Newline text) (length text))))))
    (if (> (length line) 60) (format nil "~A…" (subseq line 0 60)) line)))

(defun render-outline (parsed name &key marks)
  "Outline text. MARKS, when given, has one entry per outline entry: T (the
image defines it), NIL (it does not) or :UNKNOWN. A definition in a #+/#-
branch shows its prefix (#-sbcl), whatever the server's features. Top-level
comment blocks are listed where they are, with their comment:L locator."
  (with-text (s)
    (format s "~A (hash ~A, ~D forms~:[~;, has reader problems~])~%" name (src:parsed-source-hash parsed)
            (length (src:parsed-source-forms parsed)) (not (src:parsed-source-clean-p parsed)))
    (let* ((text (src:parsed-source-text parsed))
           (items (stable-sort
                   (append (loop for e in (src:outline parsed)
                                 for i from 0
                                 collect (list (src:outline-entry-node e) e (and marks (nth i marks))))
                           (mapcar #'list (src:comment-blocks parsed)))
                   #'< :key (lambda (item) (src:node-start (first item))))))
      (loop for (node e mark) in items
            for line = (format nil "L~A" (src:offset-line-column text (src:node-start node)))
            do (if (null e)
                   (format s "  ~5@A  comment ~A  [~A]~%" line (comment-block-title node) (path-string node))
                   (format s "  ~5@A  ~@[~A ~]~A ~A~@[ ~A~]  [~A]~@[ ~S~]~@[ ~A~]~%"
                           line (src:feature-prefix node)
                           (src:outline-entry-kind e) (string-downcase (src:outline-entry-name e))
                           (src:outline-entry-lambda-list e) (path-and-selector node (src:outline-entry-kind e) (src:outline-entry-name e))
                           (let ((doc (src:outline-entry-docstring e)))
                             (and doc (subseq doc 0 (min 70 (or (position #\Newline doc) (length doc))))))
                           (and marks (case mark ((t) "[image: defined]") ((nil) "[image: not loaded]") (t nil)))))))))

(defun render-node (parsed name node)
  (multiple-value-bind (l1) (src:offset-line-column (src:parsed-source-text parsed) (src:node-start node))
    (multiple-value-bind (l2) (src:offset-line-column (src:parsed-source-text parsed)
                                                      (max (src:node-start node) (1- (src:node-end node))))
      (format nil "~A ~A lines ~D-~D (file hash ~A)~:[~; [recovered]~]~%~A~%"
              name (path-string node) l1 l2 (src:parsed-source-hash parsed)
              (src:node-recovered-p node) (src:node-text node)))))

(defun render-edit-result (result name)
  (with-text (s)
    (format s "~:[Dry run, nothing written to~;Wrote~] ~A: ~(~A~); new file hash ~A"
            (src:edit-result-written-p result) name
            (src:edit-plan-operation (src:edit-result-plan result))
            (src:parsed-source-hash (src:edit-result-parsed result)))
    (if (or *verbose* (not (src:edit-result-written-p result)))
        (format s "~%~A" (src:edit-result-diff result))
        ;; The caller sent the code; a written edit only needs its size.
        (multiple-value-bind (added removed) (diff-line-counts (src:edit-result-diff result))
          (format s " (+~D -~D lines)~%" added removed)))))

(defun diff-line-counts (diff)
  "→ (values added removed) lines of unified DIFF."
  (let ((added 0) (removed 0))
    (dolist (line (uiop:split-string diff :separator '(#\Newline)))
      (cond ((or (alexandria:starts-with-subseq "+++" line)
                 (alexandria:starts-with-subseq "---" line)))
            ((alexandria:starts-with-subseq "+" line) (incf added))
            ((alexandria:starts-with-subseq "-" line) (incf removed))))
    (values added removed)))

;;; Live image

(defparameter *terse-frames* 4
  "Backtrace frames a terse debugger report shows.")

(defvar *job-debugger* nil
  "In a job worker (jobs.lisp): a cons whose car RENDER-DEBUGGER sets to the
debugger state the job's result shows, so the job ends as :DEBUGGER. NIL elsewhere.")

(defun render-debugger (state)
  "Text of REPL-PROTOCOL debugger STATE: level, thread, condition, restarts and
the top frames (*TERSE-FRAMES*, 12 with *VERBOSE*)."
  (when *job-debugger* (setf (car *job-debugger*) state))
  (with-text (s)
    ;; the thread id is always shown: repl-eval's thread takes it (repl-protocol 0.8.0)
    (format s "DEBUGGER level ~D~@[ (thread ~A)~]: ~A~@[ [~A]~]~%Restarts:~%"
            (repl:debugger-state-level state) (repl:debugger-state-thread state)
            (repl:debugger-state-condition state) (repl:debugger-state-condition-type state))
    (dolist (r (repl:debugger-state-restarts state))
      (format s "  ~D: [~A] ~A~%" (repl:restart-info-index r) (repl:restart-info-name r)
              (repl:restart-info-description r)))
    (let* ((frames (repl:debugger-state-frames state))
           (shown (min (if *verbose* 12 *terse-frames*) (length frames))))
      (format s "Backtrace~:[~*~; (top ~D; debug-backtrace for more)~]:~%"
              (< shown (length frames)) shown)
      (dolist (f (subseq frames 0 shown))
        (format s "  ~D: ~A~%" (repl:frame-info-index f) (repl:frame-info-description f))))
    (when *verbose*
      (format s "Next: debug-invoke-restart, debug-frame-locals, debug-eval-in-frame (or repl-eval with thread), inspect-condition.~%"))))

(defun strip-ansi (text)
  "TEXT without ANSI CSI escape sequences (Rove colours its report)."
  (with-output-to-string (out)
    (let ((i 0) (n (length text)))
      (loop while (< i n)
            do (let ((c (char text i)))
                 (if (and (char= c (code-char 27)) (< (1+ i) n) (char= (char text (1+ i)) #\[))
                     (progn (incf i 2)
                       (loop while (and (< i n) (not (alpha-char-p (char text i)))) do (incf i))
                       (incf i))
                     (progn (write-char c out) (incf i))))))))

(defparameter *build-noise-prefixes*
  '("; compiling file " "; wrote " "; compilation finished in " "; compiling (")
  "Per-file progress lines of COMPILE-FILE / LOAD; warnings and notes are kept.")

(defun quiet-build-output (text)
  "TEXT minus colour codes, per-file compile progress and runs of blank lines:
   what a load or test run says, not every fasl it wrote."
  (let* ((blank nil)
         (kept (with-output-to-string (out)
                 (dolist (line (uiop:split-string (strip-ansi text) :separator '(#\Newline)))
                   (let ((empty (zerop (length (string-trim '(#\Space #\Tab #\Return) line)))))
                     (cond ((some (lambda (p) (alexandria:starts-with-subseq p line)) *build-noise-prefixes*))
                           ((and empty blank))
                           (t (write-line line out)
                              (setf blank empty)))))))
         (trimmed (string-trim '(#\Newline) kept)))
    (if (zerop (length trimmed)) "" (format nil "~A~%" trimmed))))

(defun render-eval (result &key quiet)
  "Values, output and result id of RESULT; QUIET trims build noise from the output."
  (cond ((typep result 'repl:debugger-state) (render-debugger result))
        ;; #80: a restart taken in a compile's debugger returns its compile result
        ((typep result 'repl:compile-result) (render-compile result))
        ((repl:eval-result-aborted-p result)
         (format nil "Aborted~@[: ~A~]~%" (repl:eval-result-reason result)))
        (t (with-text (s)
             (let ((out (cond ((not quiet) (repl:eval-result-output result))
                              (*verbose* (quiet-build-output (repl:eval-result-output result)))
                              (t (drop-passing-checks
                                  (quiet-build-output (repl:eval-result-output result)))))))
               (when (plusp (length out)) (format s "Output:~%~A~&" out)))
             (cond ((and (repl:eval-result-values result) (repl:eval-result-entry result))
                    (loop for v in (repl:eval-result-values result)
                          for i from 0
                          do (format s "=> ~A   #v~D:~D~%" v (repl:eval-result-entry result) i)))
                   ((repl:eval-result-values result)
                    (format s "=> ~{~A~^~%=> ~}~%" (repl:eval-result-values result)))
                   (t (format s "; No values~%")))
             (when (repl:eval-result-id result)
               (if *verbose*
                   (format s "(result id ~A; inspect it with inspect {\"result\": ~A})~%"
                           (repl:eval-result-id result) (repl:eval-result-id result))
                   (format s "(result id ~A)~%" (repl:eval-result-id result))))))))

(defun drop-passing-checks (text)
  "TEXT without Rove's passing assertions (a ✓ line and the lines indented
under it): failures, test names and the summary stay."
  (let ((skip-indent nil))
    (with-output-to-string (out)
      (dolist (line (uiop:split-string text :separator '(#\Newline)))
        (let* ((indent (or (position #\Space line :test-not #'char=) (length line)))
               (body (subseq line indent)))
          (cond ((and skip-indent (> indent skip-indent) (plusp (length body))))
                ((alexandria:starts-with-subseq "✓" body)
                 (setf skip-indent indent))
                (t (setf skip-indent nil)
                   (write-line line out))))))))

(defun render-inspector (view &optional handle)
  "VIEW as text; HANDLE (an inspector handle id, #109) is named on the title line."
  (if (typep view 'repl:debugger-state)
      (render-debugger view)
      (with-text (s)
        (format s "~A~@[  [inspector ~A]~]~%" (repl:inspector-view-title view) handle)
        (dolist (p (repl:inspector-view-parts view))
          (ecase (repl:inspector-part-kind p)
            (:text (write-string (repl:inspector-part-text p) s))
            (:value (format s "[~A]{~D}" (repl:inspector-part-text p) (repl:inspector-part-index p)))
            (:action (format s "<~A>{action ~D}" (repl:inspector-part-text p) (repl:inspector-part-index p)))))
        (when *verbose*
          (format s "~&(inspect-part {\"index\": n} follows [value]{n}; inspect-action runs <action>; pass inspector: ~A so other clients' inspect calls do not move your view)~%"
                  (or handle "the handle"))))))

(defun lisp-file-name-p (file)
  "True when FILE (a namestring from a session) is named like Lisp source."
  (let ((dot (position #\. file :from-end t)))
    (and dot (member (subseq file (1+ dot)) '("lisp" "asd" "lsp" "cl" "ros") :test #'string-equal) t)))

(defun render-location (loc)
  (cond ((null loc) "unknown location")
        ((repl:source-location-error loc) (format nil "(~A)" (repl:source-location-error loc)))
        (t (let ((file (repl:source-location-file loc))
                 (pos (repl:source-location-position loc))
                 (line (repl:source-location-line loc)))
             (cond ((and file pos (lisp-file-name-p file) (probe-file file))
                    (let* ((parsed (cached-source file))
                           (last (max 0 (1- (length (src:source-string (src:parsed-source-text parsed)))))))
                      (format nil "~A:~A" (relative-name file) (position-string parsed (min pos last)))))
                   ;; 0.8.0: other runtimes give a line; their files are not Lisp to parse
                   ((and line file) (format nil "~A:~D" (relative-name file) line))
                   (line (format nil "line ~D" line))
                   (t (format nil "~A~@[ @~D~]" file pos)))))))

(defun render-compile (result &key (label "compile"))
  (if (typep result 'repl:debugger-state)
      (render-debugger result)
      (with-text (s)
        (format s "~A ~:[FAILED~;ok~] (~D note~:P)~:[~;, loaded~]~%" label (repl:compile-result-success-p result)
                (length (repl:compile-result-notes result)) (repl:compile-result-loaded-p result))
        (dolist (n (repl:compile-result-notes result))
          (format s "  ~(~A~) at ~A: ~A~%" (repl:compiler-note-severity n)
                  (render-location (repl:compiler-note-location n))
                  (substitute #\Space #\Newline (repl:compiler-note-message n)))))))

(defun render-xrefs (entries)
  (if (null entries)
      (format nil "No entries~%")
      (with-text (s)
        (dolist (e entries)
          (format s "~A  ~A~%" (repl:xref-entry-name e) (render-location (repl:xref-entry-location e)))))))
