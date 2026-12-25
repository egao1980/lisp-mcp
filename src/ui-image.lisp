;;; 0.25.0 (#148): the image side of the ui tools. This file is never loaded
;;; into the server (an ASDF :static-file): tools-ui.lisp keeps its text and
;;; sends it with every ui call, and the image reads it only after it found
;;; ui-protocol's agent access, in a package that is deleted again. So the
;;; one form below may name ui-protocol's exported symbols with one colon (an
;;; internal one is a reader error there), and nothing stays in the image: no
;;; definition, no interned symbol, no watch.
;;;
;;; The form is a function of the operation, the caller's name and the run's
;;; name, plus keys. It always returns one string: a datum printed in the
;;; standard syntax, made of keywords, strings, integers and lists only.
;;;   (:ok …)                                   the operation's answer
;;;   (:ask run)                                 the policy asked; DENY was invoked
;;;   (:not-actionable action path run reason explanation)
;;;   (:timeout)                                 ui-wait-for gave up
;;;   (:which-run name live-names)               no such run, or none named among several
;;;   (:dead-thread run)                         the run's UI thread has ended
;;;   (:unknown-class text) (:unknown-role text)
;;;   (:error text)                              any other ui-error
;;; Text a client sent arrives as arguments only (strings, integers, T, NIL,
;;; lists of those); role and class names are looked up, never interned.

(lambda (op agent run-name
         &key path action value value-p approve role name contains class within
           depth verbose timeout last seconds)
  (let ((stack-ui:*ui-agent* agent)
        (asked nil))
    (labels ((run-names ()
               (mapcar (lambda (row) (getf row :name)) (stack-ui:ui-runs)))
             (resolve ()
               ;; the run RUN-NAME names, or the only live one; its UI thread
               ;; must be alive, or every call below would wait for it for ever
               (let* ((names (run-names))
                      (found (cond (run-name (find run-name names :test #'string=))
                                   ((and names (null (rest names))) (first names))))
                      (run (and found (stack-ui:find-ui-run found))))
                 (unless run
                   (throw 'answer (list :which-run run-name names)))
                 (let ((thread (stack-ui:ui-run-ui-thread run)))
                   (unless (or (null thread) (bordeaux-threads:thread-alive-p thread))
                     (throw 'answer (list :dead-thread found))))
                 (setf run-name found)
                 run))
             (tree (run root depth)
               (apply #'stack-ui:ui-tree :run run
                      (append (and root (list :root root)) (and depth (list :depth depth)))))
             (data (tree)
               (with-standard-io-syntax
                   (let ((*package* (find-package "KEYWORD"))
                         (*print-readably* nil)
                         (*print-case* :downcase)
                         (*print-pretty* t)
                         (*print-right-margin* 100))
                     (prin1-to-string tree))))
             (line (run path)
               ;; the node's own outline line without its [k1 k2] part: the
               ;; caller prints the path in front, as JSON
               (let* ((text (stack-ui:ui-tree-text (tree run path 0)))
                      (line (subseq text 0 (position #\Newline text)))
                      (mark (format nil " [~{~A~^ ~}]" path))
                      (at (search mark line)))
                 (string-left-trim " "
                                   (if at
                                       (concatenate 'string (subseq line 0 at)
                                                    (subseq line (+ at (length mark))))
                                       line))))
             (rows (run paths)
               (mapcar (lambda (path) (list path (line run path))) paths))
             (class-named (text)
               (let* ((colon (position #\: text))
                      (package (find-package (if colon
                                                 (string-upcase (subseq text 0 colon))
                                                 "STACK-UI")))
                      (symbol (and package
                                   (find-symbol (string-upcase
                                                 (subseq text (if colon
                                                                  (1+ (position #\: text :from-end t))
                                                                  0)))
                                                package))))
                 (if (and symbol (find-class symbol nil))
                     symbol
                     (throw 'answer (list :unknown-class text)))))
             (criteria ()
               (append (and role
                            (list :role (or (find-symbol (string-upcase role) "KEYWORD")
                                            (throw 'answer (list :unknown-role role)))))
                       (cond (name (list :name name))
                             (contains (list :name (list :contains contains))))
                       (and class (list :class (class-named class)))
                       (and within (list :within within))))
             (explain (decision)
               (and decision
                    (with-output-to-string (s)
                      (stack-policy:policy-explain decision s))))
             (digest (run)
               (sxhash (stack-ui:ui-tree-text (tree run nil nil))))
             (answer ()
               (handler-case
                   (ecase op
                     (:list
                      (list :ok (mapcar (lambda (row)
                                          (list (getf row :name) (getf row :title)
                                                (string-downcase (getf row :backend))
                                                (string-downcase (getf row :state))
                                                (string-downcase (getf row :access))))
                                        (stack-ui:ui-runs))))
                     (:tree
                      (let ((tree (tree (resolve) path depth)))
                        (list :ok (if verbose (data tree) (stack-ui:ui-tree-text tree)))))
                     (:find
                      (let ((run (resolve)))
                        (list :ok (rows run (apply #'stack-ui:ui-find :run run (criteria))))))
                     (:wait
                      (let ((run (resolve)))
                        (list :ok (rows run (stack-ui:ui-wait-for (criteria) :run run :timeout timeout)))))
                     (:act
                      (let ((run (resolve)))
                        ;; the run's policy asks: DENY the first time (the
                        ;; server then asks the person), APPROVE once they said yes
                        (handler-bind ((stack-ui:ui-action-needs-approval
                                         (lambda (c)
                                           (setf asked t)
                                           (invoke-restart
                                            (find-restart (if approve 'stack-ui:approve 'stack-ui:deny) c)))))
                          (let ((commit (apply #'stack-ui:ui-act path action :run run
                                               (and value-p (list :value value)))))
                            (list :ok (getf commit :ops) (getf commit :changed) (getf commit :closed)
                                  (mapcar (lambda (path)
                                            (handler-case (stack-ui:ui-tree-text (tree run path nil))
                                              (stack-ui:ui-error () nil)))
                                          (getf commit :changed))
                                  ;; the run the call resolved: the caller may have named none
                                  run-name)))))
                     (:capture
                      ;; #151: an image-protocol capture is encoded as PNG here. Its symbols are
                      ;; looked up by name: this text is read in images without image-protocol too
                      (let ((capture (stack-ui:ui-capture path :run (resolve))))
                        (flet ((external (name package)
                                 (let ((package (find-package package)))
                                   (and package
                                        (multiple-value-bind (symbol status) (find-symbol name package)
                                          (and (eq status :external) symbol))))))
                          (let ((image-p (external "IMAGE-P" "STACK-IMAGE")))
                            (if (and image-p (fboundp image-p) (funcall image-p capture))
                                (let ((width (funcall (external "IMAGE-WIDTH" "STACK-IMAGE") capture))
                                      (height (funcall (external "IMAGE-HEIGHT" "STACK-IMAGE") capture))
                                      (image-error (external "IMAGE-ERROR" "STACK-IMAGE"))
                                      (encode (external "ENCODE" "STACK-ENCODING")))
                                  ;; no PNG encoder: an answer, not an error; any other condition goes on
                                  (handler-bind ((error (lambda (c)
                                                          (when (typep c image-error)
                                                            (throw 'answer (list :ok :no-png width height (princ-to-string c)))))))
                                    (let ((png (funcall (external "ENCODE-IMAGE" "STACK-IMAGE") capture :png)))
                                      ;; base64 by encoding-protocol where it is loaded; else the octets as integers
                                      (list :ok :png width height (length png)
                                            (if (and encode (fboundp encode))
                                                (funcall encode png :encoding :base64)
                                                (coerce png 'list))))))
                                (list :ok (with-standard-io-syntax
                                              (let ((*print-readably* nil))
                                                (prin1-to-string capture)))))))))
                     (:watch
                      ;; a long poll: the tree's digest once it differs from
                      ;; LAST, or after SECONDS. The watch is made before the
                      ;; comparison, so a commit between two polls is seen.
                      (let* ((run (resolve))
                             (lock (bordeaux-threads:make-lock))
                             (woken (bordeaux-threads:make-condition-variable))
                             (commits 0)
                             (token (stack-ui:ui-watch
                                     (lambda (commit)
                                       (declare (ignore commit))
                                       (bordeaux-threads:with-lock-held (lock)
                                         (incf commits)
                                         (bordeaux-threads:condition-notify woken)))
                                     :run run)))
                        (unwind-protect
                             (progn
                               (when (eql last (digest run))
                                 (let ((deadline (+ (get-internal-real-time)
                                                    (* seconds internal-time-units-per-second))))
                                   (bordeaux-threads:with-lock-held (lock)
                                     (loop while (and (zerop commits)
                                                      (< (get-internal-real-time) deadline))
                                           do (bordeaux-threads:condition-wait
                                               woken lock
                                               :timeout (/ (- deadline (get-internal-real-time))
                                                           internal-time-units-per-second)))))
                                 ;; the run may have ended, or lost its thread, meanwhile
                                 (setf run (resolve)))
                               (list :ok (digest run)))
                          (stack-ui:ui-unwatch token)))))
                 (stack-ui:ui-not-actionable (c)
                   (if (and asked (not approve))
                       (list :ask run-name)
                       (list :not-actionable
                             (string-downcase (stack-ui:ui-error-action c))
                             (stack-ui:ui-error-key-path c)
                             run-name
                             (string-downcase (stack-ui:ui-error-reason c))
                             (explain (stack-ui:ui-error-decision c)))))
                 (stack-ui:ui-wait-timeout ()
                   (list :timeout))
                 (stack-ui:ui-error (c)
                   (list :error (princ-to-string c))))))
      (let ((datum (catch 'answer (answer))))
        ;; not readably: SBCL would print a base-string as #A(…)
        (with-standard-io-syntax
            (let ((*print-readably* nil))
              (prin1-to-string datum)))))))
