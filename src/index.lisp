(in-package #:lisp-mcp)

;;; #91: the code index. For each project file it keeps a small summary: the
;;; symbol names it mentions, its package forms, its macro heads. A file is
;;; read again only when its write date or size changed, a directory listed
;;; again only when its write date did. Tools ask the index which files can
;;; matter and parse only those: find-definitions and find-references the
;;; files naming the symbol, source-packages the package forms, indentation
;;; the macro files, learned again only when a macro or package form changed.

(defvar *code-index-limit* (* 64 1024 1024)
  "#91: estimated heap bytes the code index keeps (file summaries, package
forms, directory listings). Past it the least recently used are dropped, and
made again when asked for.")

(defvar *files-read* :off
  "#91, for tests: bound to a list, CACHED-SOURCE pushes onto it the namestring
of every file it reads from disk.")

(defvar *directories-listed* :off
  "#91, for tests: bound to a list, the index pushes onto it the namestring of
every directory it lists.")

(defvar *racy-window* 1
  "#91: seconds after a write in which a file or directory is looked at again
whatever its date (a later write in that second keeps the date). Tests
bind it negative to trust every date.")

(defvar *search-seconds* 60
  "#192: seconds one search of the whole root (source-find-*, source-packages)
may read files. Past it the call answers with what it found and says that it
is partial.")

(defun stable-date-p (date checked)
  "True when something with write DATE, looked at at CHECKED (universal time),
is older than the second it was looked at in: a later write changes its date."
  (and date checked (< date (- checked *racy-window*))))

(defun path-stat (pathname)
  "→ (values write-date size) of PATHNAME, symlinks followed; NIL when it is
gone. Where the stat fails (a platform without the binding, a directory on
Windows) the portable calls answer; a directory's date may then be NIL."
  (handler-case (let ((s (fs:stat pathname)))
                  (values (fs:file-stat-mtime s) (fs:file-stat-size s)))
    (error ()
      (let ((true (probe-file pathname)))
        (cond ((null true) nil)
              ((uiop:directory-pathname-p true)
               (values (ignore-errors (file-write-date true)) 0))
              (t (values (file-write-date true)
                         (with-open-file (in true :element-type '(unsigned-byte 8))
                           (file-length in)))))))))

(defstruct (file-summary (:conc-name summary-))
  "#91: what the index keeps of one file."
  (date nil)
  (size nil)
  ;; universal time the file was read at
  (checked nil)
  ;; sorted SXHASHes of the symbol names outside the package forms
  (symbols (make-array 0 :element-type 'fixnum) :type (simple-array fixnum (*)))
  ;; sorted SXHASHes of the symbol names and strings in the package forms
  (package-symbols (make-array 0 :element-type 'fixnum) :type (simple-array fixnum (*)))
  ;; NIL, or the package forms at their lines and columns, blanks elsewhere
  (package-text nil)
  ;; PACKAGE-TEXT read, made when first asked for
  (package-source nil)
  ;; true when the file defines macros (top level, PROGN, EVAL-WHEN)
  (macro-p nil)
  ;; what learning indentation reads in the file: in-package names, package forms, macro heads
  (indent-key nil)
  ;; why the file could not be read, or NIL
  (error nil)
  (bytes 0)
  (tick 0))

(defstruct (dir-listing (:conc-name listing-))
  "#91: the Lisp files and subdirectories of one directory."
  date checked (files '()) (subdirs '()) (bytes 0) (tick 0))

(defclass code-index ()
  ((files :initform (make-hash-table :test #'equal) :reader index-files
          :documentation "Namestring → FILE-SUMMARY.")
   (dirs :initform (make-hash-table :test #'equal) :reader index-dirs
         :documentation "Directory namestring → DIR-LISTING.")
   (bytes :initform 0 :accessor index-bytes
          :documentation "Estimated heap the summaries and listings take.")
   (clock :initform 0 :accessor index-clock)
   (indent-generation :initform 0 :accessor index-indent-generation
                      :documentation "Changes when an INDENT-KEY does, or a file with one comes or goes.")
   (package-generation :initform 0 :accessor index-package-generation
                       :documentation "Changes when a PACKAGE-TEXT does, or a file with one comes or goes.")
   (models :initform '() :accessor index-models
           :documentation "((scope generation . package-model) …), newest first.")
   (disk :initform '() :accessor index-disk
         :documentation "#93: ((root-namestring . file) …), longest root first: where each root's
summaries are kept (index-file.lisp). NIL: off.")
   (dirty :initform '() :accessor index-dirty
          :documentation "#93: root namestrings whose summaries changed since their file was written.")
   (lock :initform (bt2:make-lock :name "lisp-mcp code index") :reader index-lock)
   (save-lock :initform (bt2:make-lock :name "lisp-mcp code index file") :reader index-save-lock
              :documentation "#93: one save of the index files at a time."))
  (:documentation "#91: per-file summaries and directory listings, for every project under the root."))

(defun state-index (&optional (state *state*))
  (let ((cache (state-cache state)))
    (bt2:with-lock-held ((cache-lock cache))
      (or (cache-index cache)
          (setf (cache-index cache)
                (let ((index (make-instance 'code-index)))
                  ;; #93: summaries kept on disk, loaded before anyone asks the index
                  (when (state-index-cache state) (attach-index-files index state))
                  index))))))

(defun note-index-change (index key)
  "#93: KEY's summary changed: its root's file is written at the next save.
INDEX-LOCK is held; nothing when the index is not kept on disk."
  (alexandria:when-let ((root (car (find-if (lambda (r) (eql 0 (search (car r) key))) (index-disk index)))))
    (pushnew root (index-dirty index) :test #'string=)))

;;; Listings

(defun lisp-file-p (pathname)
  (and (member (pathname-type pathname) '("lisp" "asd") :test #'equal) t))

(defun hidden-directory-p (directory)
  (let ((name (car (last (pathname-directory directory)))))
    (and (stringp name) (plusp (length name)) (char= (char name 0) #\.))))

(defun symlink-p (directory)
  (eq :symlink (ignore-errors (fs:file-stat-kind (fs:stat (string-right-trim "/\\" (namestring directory))
                                                          :follow-symlinks nil)))))

(defun list-directory (directory)
  "→ (values files subdirectories) of DIRECTORY now: Lisp files, and the
directories that are neither hidden nor symlinks, each sorted."
  (unless (eq *directories-listed* :off) (push (namestring directory) *directories-listed*))
  (flet ((sorted (paths) (sort paths #'string< :key #'namestring)))
    (values (sorted (remove-if-not #'lisp-file-p (uiop:directory-files directory)))
            (sorted (remove-if (lambda (d) (or (hidden-directory-p d) (symlink-p d)))
                               (uiop:subdirectories directory))))))

(defun listing-size (files subdirs)
  (+ 96 (loop for p in (append files subdirs) sum (+ 64 (* 4 (length (namestring p)))))))

(defun index-listing (index directory now)
  "→ (values files subdirectories) of DIRECTORY (a pathname), listed again only
when its write date changed (every time when it has none)."
  (let ((key (namestring directory))
        (date (path-stat directory)))
    (bt2:with-lock-held ((index-lock index))
      (let ((entry (gethash key (index-dirs index))))
        (when entry
          (when (and date (eql date (listing-date entry)) (stable-date-p date (listing-checked entry)))
            (setf (listing-tick entry) (incf (index-clock index)))
            (return-from index-listing (values (listing-files entry) (listing-subdirs entry))))
          (decf (index-bytes index) (listing-bytes entry))
          (remhash key (index-dirs index)))))
    (cond ((and (null date) (not (uiop:directory-exists-p directory)))
           (values '() '()))
          ((null date)
           (list-directory directory))
          (t
           (multiple-value-bind (files subdirs) (list-directory directory)
             (let ((entry (make-dir-listing :date date :checked now :files files :subdirs subdirs
                                            :bytes (listing-size files subdirs))))
               (bt2:with-lock-held ((index-lock index))
                 (let ((old (gethash key (index-dirs index))))
                   (when old (decf (index-bytes index) (listing-bytes old))))
                 (setf (listing-tick entry) (incf (index-clock index))
                       (gethash key (index-dirs index)) entry)
                 (incf (index-bytes index) (listing-bytes entry))))
             (values files subdirs))))))

(defun project-files (&key (state *state*) directory)
  "Every .lisp / .asd file under DIRECTORY (default the root), sorted; hidden
and symlinked directories skipped. #91: a directory is listed again only
when its write date changed."
  (let ((index (state-index state))
        (now (get-universal-time))
        (out '()))
    (labels ((walk (dir)
               (multiple-value-bind (files subdirs) (index-listing index dir now)
                 (setf out (revappend files out))
                 (mapc #'walk subdirs))))
      (walk (uiop:ensure-directory-pathname (or directory (state-root state)))))
    (sort out #'string< :key #'namestring)))

(defun lisp-files-at-most-p (directory limit &key (state *state*))
  "#138: true when DIRECTORY holds at most LIMIT Lisp files (hidden and
symlinked directories skipped, as PROJECT-FILES). Stops listing past LIMIT."
  (let ((index (state-index state))
        (now (get-universal-time))
        (count 0))
    (labels ((walk (dir)
               (multiple-value-bind (files subdirs) (index-listing index dir now)
                 (when (> (incf count (length files)) limit)
                   (return-from lisp-files-at-most-p nil))
                 (mapc #'walk subdirs))))
      (walk (uiop:ensure-directory-pathname directory))
      t)))

;;; Summaries

(defun hash-vector (table)
  "The keys of TABLE (fixnums), sorted."
  (let ((v (make-array (hash-table-count table) :element-type 'fixnum))
        (i 0))
    (maphash (lambda (k v2) (declare (ignore v2)) (setf (aref v i) k) (incf i)) table)
    (sort v #'<)))

(defun package-form-nodes (parsed)
  "The package forms of PARSED, in order."
  (let ((model (src:build-package-model (list parsed))))
    (sort (remove-duplicates (remove nil (mapcar #'src:package-info-node (src:package-model-packages model))))
          #'< :key #'src:node-start)))

(defun package-forms-text (parsed nodes)
  "The text of NODES at their lines and columns, blanks elsewhere: a position
in it is the same line and column in PARSED."
  (let ((text (src:parsed-source-text parsed))
        (line 1)
        (column 0))
    (with-output-to-string (s)
      (dolist (node nodes)
        (multiple-value-bind (l c) (src:offset-line-column text (src:node-start node))
          (when (> l line)
            (loop repeat (- l line) do (terpri s))
            (setf line l column 0))
          (let ((pad (if (> c column) (- c column) (if (zerop column) 0 1))))
            (loop repeat pad do (write-char #\Space s))
            (incf column pad))
          (let* ((form (src:node-text node))
                 (newline (position #\Newline form :from-end t)))
            (write-string form s)
            (incf line (count #\Newline form))
            (setf column (if newline
                             (- (length form) newline 1)
                             (+ column (length form))))))))))

(defun macro-heads (parsed)
  "Name and lambda list text of each DEFMACRO of PARSED (top level, PROGN, EVAL-WHEN)."
  (let ((heads '()))
    (labels ((walk (form)
               (let ((head (src:node-head-name form)))
                 (cond ((null head))
                       ((string-equal head "DEFMACRO")
                        (let ((forms (src:node-forms form)))
                          (push (format nil "~{~A~^ ~}" (mapcar #'src:node-text (subseq forms 1 (min 3 (length forms)))))
                                heads)))
                       ((member head '("PROGN" "EVAL-WHEN") :test #'string-equal)
                        (mapc #'walk (src:node-forms form)))))))
      (mapc #'walk (src:parsed-source-forms parsed)))
    (nreverse heads)))

(defun summarize-source (parsed date size checked)
  "A FILE-SUMMARY of PARSED."
  (let* ((package-nodes (package-form-nodes parsed))
         (spans (mapcar (lambda (n) (cons (src:node-start n) (src:node-end n))) package-nodes))
         (outside (make-hash-table))
         (inside (make-hash-table))
         (package-text (and package-nodes (package-forms-text parsed package-nodes)))
         (macros (macro-heads parsed)))
    (src:walk-nodes (lambda (n)
                      (let ((kind (src:node-kind n)))
                        (when (member kind '(:symbol :string))
                          (let* ((start (src:node-start n))
                                 (in (find-if (lambda (span) (and (<= (car span) start) (< start (cdr span)))) spans))
                                 (value (src:node-value n))
                                 (name (cond ((and (eq kind :symbol) (src:symbol-token-p value))
                                              (src:symbol-token-name value))
                                             ((and in (eq kind :string) (stringp value))
                                              (string-upcase value)))))
                            (when name
                              (setf (gethash (sxhash name) (if in inside outside)) t))))))
                    (src:parsed-source-nodes parsed))
    (let ((symbols (hash-vector outside))
          (package-symbols (hash-vector inside)))
      (make-file-summary
       :date date :size size :checked checked
       :symbols symbols :package-symbols package-symbols
       :package-text package-text :macro-p (and macros t)
       :indent-key (and (or macros package-text)
                        (list (mapcar #'cdr (src:source-packages parsed)) package-text macros))
       :bytes (+ 256 (* 8 (+ (length symbols) (length package-symbols)))
                 ;; the text, and the parsed package forms when they are made
                 (* 12 (length package-text))
                 (loop for m in macros sum (* 4 (length m))))))))

(defun install-summary (index key summary)
  "Put SUMMARY for KEY; the generations change with what they cover."
  (bt2:with-lock-held ((index-lock index))
    (let ((old (gethash key (index-files index))))
      (when old (decf (index-bytes index) (summary-bytes old)))
      (unless (equal (and old (summary-indent-key old)) (summary-indent-key summary))
        (incf (index-indent-generation index)))
      (unless (equal (and old (summary-package-text old)) (summary-package-text summary))
        (incf (index-package-generation index)))
      (setf (summary-tick summary) (incf (index-clock index))
            (gethash key (index-files index)) summary)
      (incf (index-bytes index) (summary-bytes summary))
      (note-index-change index key))))

(defun drop-summary-locked (index key)
  "Remove KEY's summary; INDEX-LOCK is held."
  (let ((old (gethash key (index-files index))))
    (when old
      (decf (index-bytes index) (summary-bytes old))
      (when (summary-indent-key old) (incf (index-indent-generation index)))
      (when (summary-package-text old) (incf (index-package-generation index)))
      (remhash key (index-files index))
      (note-index-change index key))))

(defun forget-summary (pathname &key (state *state*))
  "Make PATHNAME's summary stale (this server wrote the file)."
  (let ((index (state-index state)))
    (bt2:with-lock-held ((index-lock index))
      (let ((s (gethash (namestring pathname) (index-files index))))
        (when s
          (setf (summary-date s) nil)
          (note-index-change index (namestring pathname)))))))

(defun ensure-summary (index pathname &key (state *state*) (keep t))
  "PATHNAME's summary, made again (the file read) only when the file changed.
KEEP as for CACHED-SOURCE."
  (let ((key (namestring pathname))
        (now (get-universal-time)))
    (multiple-value-bind (date size) (path-stat pathname)
      (unless date
        (bt2:with-lock-held ((index-lock index)) (drop-summary-locked index key))
        (forget-source pathname :state state)
        (return-from ensure-summary (make-file-summary :error "deleted")))
      (bt2:with-lock-held ((index-lock index))
        (let ((s (gethash key (index-files index))))
          (when (and s (eql date (summary-date s)) (eql size (summary-size s))
                     (stable-date-p date (summary-checked s)))
            (setf (summary-tick s) (incf (index-clock index)))
            (return-from ensure-summary s))))
      (let ((fresh (handler-case (summarize-source (cached-source pathname :state state :keep keep) date size now)
                     (error (e)
                       (forget-source pathname :state state)
                       (make-file-summary :date date :size size :checked now :bytes 256
                                          :error (substitute #\Space #\Newline (princ-to-string e)))))))
        (install-summary index key fresh)
        fresh))))

(defun prune-index (index directory files)
  "Drop the summaries under DIRECTORY of files not in FILES (deleted, moved)."
  (let ((prefix (namestring directory))
        (present (make-hash-table :test #'equal)))
    (dolist (f files) (setf (gethash (namestring f) present) t))
    (bt2:with-lock-held ((index-lock index))
      (dolist (key (loop for key being the hash-keys of (index-files index)
                         when (and (eql 0 (search prefix key)) (not (gethash key present)))
                           collect key))
        (drop-summary-locked index key)))))

(defun trim-index (index)
  "Drop the least recently used summaries and listings past *CODE-INDEX-LIMIT*,
down to nine tenths of it."
  (bt2:with-lock-held ((index-lock index))
    (when (> (index-bytes index) *code-index-limit*)
      (let ((all '()))
        (maphash (lambda (k s) (push (list (summary-tick s) :file k) all)) (index-files index))
        (maphash (lambda (k l) (push (list (listing-tick l) :dir k) all)) (index-dirs index))
        (loop for (nil kind key) in (sort all #'< :key #'first)
              while (> (index-bytes index) (floor (* 9 *code-index-limit*) 10))
              do (if (eq kind :file)
                     (drop-summary-locked index key)
                     (let ((l (gethash key (index-dirs index))))
                       (decf (index-bytes index) (listing-bytes l))
                       (remhash key (index-dirs index)))))
        (setf (index-models index) '())))))

(defun make-search-gate ()
  "#192: a function of no arguments that a search of the whole root calls before
each file: NIL while it may go on, else why it must stop (*SEARCH-SECONDS* are
over, or the heap has little room). Once it stops a search it keeps doing so."
  (let ((end (+ (get-internal-real-time)
                (* *search-seconds* internal-time-units-per-second)))
        (stop nil))
    (lambda ()
      (or stop
          (setf stop (cond ((>= (get-internal-real-time) end)
                            (format nil "the ~D s time limit of one search was reached" *search-seconds*))
                           ((not (heap-headroom-p)) "the server's heap has little room")))))))

(defun index-scope (directory &key (state *state*) (progress-message "Indexing") (keep t)
                                (gate (constantly nil)))
  "#91: the summaries of the Lisp files under DIRECTORY, a file read only when
it changed. → (values ((pathname . summary) …) skipped left), SKIPPED as
PROJECT-SOURCES gives it. KEEP NIL (a scan of the root) leaves the files it
reads out of the parsed-source cache. #192: GATE (MAKE-SEARCH-GATE) can stop
the scan; LEFT counts the files it did not look at. What was indexed stays, so
the next scan goes on from there."
  (let* ((index (state-index state))
         (files (project-files :state state :directory directory))
         (skipped '())
         (left 0))
    (prune-index index directory files)
    (prune-cache directory (mapcar #'namestring files) :state state)
    (let ((entries (call-with-progress
                    files progress-message
                    (lambda (file)
                      (if (funcall gate)
                          (progn (incf left) nil)
                          (let ((summary (ensure-summary index file :state state :keep keep)))
                            (if (summary-error summary)
                                (progn (push (cons (relative-name file :state state) (summary-error summary)) skipped)
                                  nil)
                                (cons file summary))))))))
      (trim-index index)
      (values (remove nil entries) (nreverse skipped) left))))

;;; Queries

(defun mentions-p (vector name)
  "True when VECTOR (sorted SXHASHes) may hold NAME."
  (let ((h (sxhash name))
        (lo 0)
        (hi (length vector)))
    (loop while (< lo hi)
          do (let ((mid (floor (+ lo hi) 2)))
               (if (< (aref vector mid) h) (setf lo (1+ mid)) (setf hi mid))))
    (and (< lo (length vector)) (= (aref vector lo) h))))

(defun package-source (pathname summary)
  "SUMMARY's package forms read, at their places in PATHNAME (made once)."
  (or (summary-package-source summary)
      (setf (summary-package-source summary)
            (src:read-source (summary-package-text summary) :path (namestring pathname)))))

(defun scope-package-model (entries scope &key (state *state*) (keep t))
  "Package model of the package forms in ENTRIES (INDEX-SCOPE of SCOPE),
kept while no package form changed. KEEP NIL (#192: ENTRIES are not all of
SCOPE's files) does not keep it for the next call."
  (let ((index (state-index state))
        (key (namestring scope)))
    (bt2:with-lock-held ((index-lock index))
      (let ((hit (assoc key (index-models index) :test #'string=)))
        (when (and hit (eql (second hit) (index-package-generation index)))
          (return-from scope-package-model (cddr hit)))))
    (let* ((generation (bt2:with-lock-held ((index-lock index)) (index-package-generation index)))
           (model (src:build-package-model
                   (loop for (path . s) in entries
                         when (summary-package-text s) collect (package-source path s)))))
      (when keep
        (bt2:with-lock-held ((index-lock index))
          (let ((others (remove key (index-models index) :key #'first :test #'string=)))
            (setf (index-models index)
                  (cons (list* key generation model) (subseq others 0 (min 3 (length others))))))))
      model)))

(defun map-sources-naming (function entries name gate)
  "Call FUNCTION on the parsed source of each of ENTRIES that may name NAME
(upcased): the file, or only its package forms when only they do. → (values
skipped left), as INDEX-SCOPE gives them. #192: one parsed file is held at a
time (it takes about 25 times its size), and GATE can stop the search."
  (let ((skipped '())
        (left 0))
    (loop for (path . s) in entries
          for in-file = (mentions-p (summary-symbols s) name)
          when (or in-file
                   (and (summary-package-text s) (mentions-p (summary-package-symbols s) name)))
            do (cond ((funcall gate) (incf left))
                     (in-file
                      (let ((source (handler-case (cached-source path :keep nil)
                                      (error (e)
                                        (push (cons (relative-name path) (substitute #\Space #\Newline (princ-to-string e)))
                                              skipped)
                                        nil))))
                        (when source (funcall function source))))
                     (t (funcall function (package-source path s)))))
    (values (nreverse skipped) left)))

(defun indentation-sources (entries)
  "What learning indentation reads of ENTRIES: the macro files, and the
package forms of the others. #137: macro files past the read budget
(MAKE-READ-BUDGET) are left out, so a huge root cannot exhaust the heap."
  (let ((budget (make-read-budget)))
    (loop for (path . s) in entries
          when (summary-macro-p s)
            append (and (funcall budget path)
                        (handler-case (list (cached-source path)) (error () '())))
          else when (summary-package-text s)
                 collect (package-source path s))))
