(in-package #:lisp-mcp)

;;; #91: the code index. For each project file it keeps a small summary: the
;;; symbol names it mentions, its package forms, its macro heads. A file is
;;; read again only when its write date or size changed, a directory listed
;;; again only when its write date did. Tools ask the index which files can
;;; matter and parse only those: find-definitions and find-references the
;;; files naming the symbol, source-packages the package forms, indentation
;;; the macro files, learned again only when a macro or package form changed.

(defvar *code-index-limit* (* 160 1024 1024)
  "#91: estimated heap bytes the code index keeps (file summaries, package
forms, directory listings). Past it the least recently used are dropped, and
made again when asked for: a root that does not fit is read over and over
(#213; 18,000 files in 75,000 directories take about 120 MB).")

(defvar *files-read* nil
  "#91, for tests: bound to a list of one element, CACHED-SOURCE pushes onto
that element the namestring of each file it reads (the index thread does, too).")

(defvar *directories-listed* nil
  "#91, for tests: bound to a list of one element, the index pushes onto that
element the namestring of each directory it lists.")

(defvar *racy-window* 1
  "#91: seconds after a write in which a file or directory is looked at again
whatever its date (a later write in that second keeps the date). Tests
bind it negative to trust every date.")

(defvar *search-seconds* 40
  "#192: seconds one search of the whole root (source-find-*, source-packages)
waits for the index and reads files; then it answers with what it has and says
how many files are left. Under the 60 s after which MCP clients give up.")

(defvar *project-seconds* 4/10
  "#213: seconds a call on one file waits until the index knows the macros of
the file's repository. The index goes on in its own thread after that.")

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
  ;; the PACKAGE-INFOs of PACKAGE-TEXT; NIL also until SUMMARY-PACKAGE-INFOS reads it
  (packages nil)
  ;; true when the file defines macros (top level, PROGN, EVAL-WHEN)
  (macro-p nil)
  ;; what learning indentation reads in the file: in-package names, package forms, macro heads
  (indent-key nil)
  ;; why the file could not be read, or NIL
  (error nil)
  (bytes 0)
  (tick 0))

(defstruct (dir-listing (:conc-name listing-))
  "#91: the Lisp files and subdirectories of one directory. REPOSITORY: it holds
.git (#213)."
  date checked (files '()) (subdirs '()) (repository nil) (bytes 0) (tick 0))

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
   (builds :initform '() :accessor index-builds
           :documentation "#213: the INDEX-BUILDs running now.")
   (models :initform '() :accessor index-models
           :documentation "((scope generation . package-model) …), newest first.")
   (disk :initform '() :accessor index-disk
         :documentation "#93: ((root-namestring . file) …), longest root first: the database that keeps
each root's summaries (index-db.lisp). NIL: off.")
   (dirty :initform (make-hash-table :test #'equal) :reader index-dirty
          :documentation "#93, #217: namestring → T for each summary changed since it was written.")
   (evicted-p :initform nil :accessor index-evicted-p
              :documentation "#217: true once a summary was left out of FILES for its size, not for its
file: STORED-SUMMARY may have it.")
   (attached :initform nil :accessor index-attached
             :documentation "#213: true once the databases were read, by the first index thread.")
   (lock :initform (bt2:make-lock :name "lisp-mcp code index") :reader index-lock)
   (save-lock :initform (bt2:make-lock :name "lisp-mcp code index database") :reader index-save-lock
              :documentation "#93: one use of the databases at a time. Taken before LOCK, never inside it."))
  (:documentation "#91: per-file summaries and directory listings, for every project under the root."))

(defun state-index (&optional (state *state*))
  (let ((cache (state-cache state)))
    (bt2:with-lock-held ((cache-lock cache))
      (or (cache-index cache)
          (setf (cache-index cache) (make-instance 'code-index))))))

(defun note-index-change (index key)
  "#93: KEY's summary changed: its row is written at the next save. INDEX-LOCK
is held; nothing when the index is not kept on disk."
  (when (index-disk index)
    (setf (gethash key (index-dirty index)) t)))

;;; Listings

(defun lisp-file-p (pathname)
  (and (member (pathname-type pathname) '("lisp" "asd") :test #'equal) t))

(defun hidden-directory-p (directory)
  (let ((name (car (last (pathname-directory directory)))))
    (and (stringp name) (plusp (length name)) (char= (char name 0) #\.))))

(defun symlink-p (directory)
  (eq :symlink (ignore-errors (fs:file-stat-kind (fs:stat (string-right-trim "/\\" (namestring directory))
                                                          :follow-symlinks nil)))))

(defvar *skipped-directories* '("node_modules")
  "#213: directories a scan does not go into: a name, for each directory of that
name, or an absolute path (--skip). A file in one can still be read and edited.")

(defun skipped-directory-p (directory)
  "#213: *SKIPPED-DIRECTORIES*, and macOS's ~/Library (the data of other apps)."
  (let ((name (car (last (pathname-directory directory))))
        (path (string-right-trim "/" (namestring directory))))
    (or (some (lambda (skipped)
                (if (find #\/ skipped)
                    (string= path (string-right-trim "/" skipped))
                    (equal name skipped)))
              *skipped-directories*)
        (and (equal name "Library") (uiop:os-macosx-p)
             (equal directory (merge-pathnames "Library/" (user-homedir-pathname)))))))

(defun list-directory (directory)
  "→ (values files subdirectories repository-p) of DIRECTORY now: Lisp files, the
directories that are neither hidden nor symlinks, each sorted, and whether it
holds .git (a directory, or the file a worktree has)."
  (when *directories-listed* (push (namestring directory) (first *directories-listed*)))
  (flet ((sorted (paths) (sort paths #'string< :key #'namestring)))
    (values (sorted (remove-if-not #'lisp-file-p (uiop:directory-files directory)))
            (sorted (remove-if (lambda (d) (or (hidden-directory-p d) (skipped-directory-p d) (symlink-p d)))
                               (uiop:subdirectories directory)))
            (and (probe-file (merge-pathnames ".git" directory)) t))))

(defun listing-size (files subdirs)
  (+ 96 (loop for p in (append files subdirs) sum (+ 64 (* 4 (length (namestring p)))))))

(defun index-listing (index directory now)
  "→ (values files subdirectories repository-p) of DIRECTORY (a pathname), listed
again only when its write date changed (every time when it has none)."
  (let ((key (namestring directory))
        (date (path-stat directory)))
    (bt2:with-lock-held ((index-lock index))
      (let ((entry (gethash key (index-dirs index))))
        (when entry
          (when (and date (eql date (listing-date entry)) (stable-date-p date (listing-checked entry)))
            (setf (listing-tick entry) (incf (index-clock index)))
            (return-from index-listing
              (values (listing-files entry) (listing-subdirs entry) (listing-repository entry))))
          (decf (index-bytes index) (listing-bytes entry))
          (remhash key (index-dirs index)))))
    (cond ((and (null date) (not (uiop:directory-exists-p directory)))
           (values '() '() nil))
          ((null date)
           (list-directory directory))
          (t
           (multiple-value-bind (files subdirs repository) (list-directory directory)
             (let ((entry (make-dir-listing :date date :checked now :files files :subdirs subdirs
                                            :repository repository
                                            :bytes (listing-size files subdirs))))
               (bt2:with-lock-held ((index-lock index))
                 (let ((old (gethash key (index-dirs index))))
                   (when old (decf (index-bytes index) (listing-bytes old))))
                 (setf (listing-tick entry) (incf (index-clock index))
                       (gethash key (index-dirs index)) entry)
                 (incf (index-bytes index) (listing-bytes entry))))
             (values files subdirs repository))))))

(defun project-files (&key (state *state*) directory (nested t) (stop (constantly nil)))
  "Every .lisp / .asd file under DIRECTORY (default the root), sorted; hidden
and symlinked directories skipped. #91: a directory is listed again only
when its write date changed. #213: NESTED NIL leaves out the repositories
(directories with .git) below DIRECTORY. STOP, a function, is asked before each
directory. Second value: true when these are all the files under DIRECTORY.
Third: true when STOP ended the listing."
  (let ((index (state-index state))
        (now (get-universal-time))
        (top (uiop:ensure-directory-pathname (or directory (state-root state))))
        (all t)
        (stopped nil)
        (out '()))
    (labels ((walk (dir)
               (if (funcall stop)
                   (setf all nil stopped t)
                   (multiple-value-bind (files subdirs repository) (index-listing index dir now)
                     (cond ((or nested (not repository) (eq dir top))
                            (setf out (revappend files out))
                            (mapc #'walk subdirs))
                           (t (setf all nil)))))))
      (walk top))
    (values (sort out #'string< :key #'namestring) all stopped)))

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
  (let* ((package-nodes (src:package-forms parsed))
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
       :package-text package-text :packages (src:package-infos parsed) :macro-p (and macros t)
       :indent-key (and (or macros package-text)
                        (list (mapcar #'cdr (src:source-packages parsed)) package-text macros))
       :bytes (+ 256 (* 8 (+ (length symbols) (length package-symbols)))
                 ;; the text, and the names in PACKAGES
                 (* 8 (length package-text))
                 (loop for m in macros sum (* 4 (length m))))))))

(defun install-summary (index key summary &key (changed t))
  "Put SUMMARY for KEY; the generations change with what they cover. CHANGED
NIL: it is the one on disk."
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
      (when changed (note-index-change index key)))))

(defun drop-summary-locked (index key &key (changed t))
  "Remove KEY's summary; INDEX-LOCK is held. CHANGED NIL: its row on disk stays."
  (let ((old (gethash key (index-files index))))
    (when old
      (decf (index-bytes index) (summary-bytes old))
      (when (summary-indent-key old) (incf (index-indent-generation index)))
      (when (summary-package-text old) (incf (index-package-generation index)))
      (remhash key (index-files index))
      (if changed
          (note-index-change index key)
          (setf (index-evicted-p index) t)))))

(defun forget-summary (pathname &key (state *state*))
  "Make PATHNAME's summary stale (this server wrote the file)."
  (let ((index (state-index state)))
    (bt2:with-lock-held ((index-lock index))
      (let ((s (gethash (namestring pathname) (index-files index))))
        (when s
          (setf (summary-date s) nil)
          (note-index-change index (namestring pathname)))))))

(defun ensure-summary (index pathname &key (state *state*) (keep t) (read t))
  "PATHNAME's summary, made again (the file read) only when the file changed.
KEEP as for CACHED-SOURCE. READ NIL: NIL in place of reading the file."
  (let ((key (namestring pathname))
        (now (get-universal-time)))
    (multiple-value-bind (date size) (path-stat pathname)
      (unless date
        (bt2:with-lock-held ((index-lock index)) (drop-summary-locked index key))
        (forget-source pathname :state state)
        (return-from ensure-summary (make-file-summary :error "deleted")))
      (flet ((current-p (s)
               (and s (eql date (summary-date s)) (eql size (summary-size s))
                    (stable-date-p date (summary-checked s)))))
        (let ((known (bt2:with-lock-held ((index-lock index))
                       (let ((s (gethash key (index-files index))))
                         (when (current-p s)
                           (setf (summary-tick s) (incf (index-clock index)))
                           (return-from ensure-summary s))
                         s))))
          ;; #217: one dropped for its size is on disk
          (unless known
            (let ((stored (stored-summary index key)))
              (when (current-p stored)
                (install-summary index key stored :changed nil)
                (return-from ensure-summary stored))))))
      (when read
        (let ((fresh (handler-case (summarize-source (cached-source pathname :state state :keep keep) date size now)
                       (error (e)
                         (forget-source pathname :state state)
                         (make-file-summary :date date :size size :checked now :bytes 256
                                            :error (substitute #\Space #\Newline (princ-to-string e)))))))
          (install-summary index key fresh)
          fresh)))))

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
down to nine tenths of it. #217: a summary not written to disk yet stays."
  (bt2:with-lock-held ((index-lock index))
    (when (> (index-bytes index) *code-index-limit*)
      (let ((all '()))
        (maphash (lambda (k s)
                   (unless (gethash k (index-dirty index)) (push (list (summary-tick s) :file k) all)))
                 (index-files index))
        (maphash (lambda (k l) (push (list (listing-tick l) :dir k) all)) (index-dirs index))
        (loop for (nil kind key) in (sort all #'< :key #'first)
              while (> (index-bytes index) (floor (* 9 *code-index-limit*) 10))
              do (if (eq kind :file)
                     (drop-summary-locked index key :changed nil)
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

(defun report-indexing (done total)
  "Progress of the call being handled, about every 5 %."
  (when (and (plusp done)
             (or (= done total) (zerop (mod done (max 1 (floor total 20))))))
    (progress done total "Indexing ~D/~D" done total)))

(defun index-scope (directory &key (state *state*) (keep t) (gate (constantly nil)) (nested t) (read t)
                                (report #'report-indexing))
  "#91: the summaries of the Lisp files under DIRECTORY, a file read only when
it changed. → (values ((pathname . summary) …) skipped left), SKIPPED as
PROJECT-SOURCES gives it. KEEP NIL (a scan of the root) leaves the files it
reads out of the parsed-source cache. #192: GATE (MAKE-SEARCH-GATE) can stop
the scan; LEFT counts the files it did not look at. What was indexed stays, so
the next scan goes on from there. #213: READ NIL reads no file: LEFT counts the
ones that need it. NESTED as for PROJECT-FILES. REPORT is called with the
number of files looked at and of all of them."
  (multiple-value-bind (files all stopped) (project-files :state state :directory directory :nested nested :stop gate)
    (let ((index (state-index state))
          (total (length files))
          (entries '())
          (skipped '())
          (left 0))
      (when all
        (prune-index index directory files)
        (prune-cache directory (mapcar #'namestring files) :state state))
      (funcall report 0 total)
      (loop for file in files
            for i from 1
            for summary = (and (not (funcall gate))
                               (ensure-summary index file :state state :keep keep :read read))
            do (cond ((null summary) (incf left))
                     ((summary-error summary)
                      (push (cons (relative-name file :state state) (summary-error summary)) skipped))
                     (t (push (cons file summary) entries)))
               (funcall report i total))
      (trim-index index)
      ;; the files a stopped listing did not see count as one
      (values (nreverse entries) (nreverse skipped) (if stopped (1+ left) left)))))

;;; #213: the index is built in a thread of its own, one for each directory
;;; asked for. A call waits for it as long as it can afford and then goes on
;;; with what is known; calls at once share one build.

(defparameter *index-thread-specials*
  '(*files-read* *directories-listed* *racy-window* *source-cache-limit* *code-index-limit* *project-heap-fraction*)
  "Variables an index thread takes over from the call that starts it.")

(defstruct (index-build (:conc-name build-))
  "#213: one pass of an index thread over DIRECTORY (NESTED as for
PROJECT-FILES). DONE of TOTAL files so far; ENTRIES, SKIPPED and LEFT are
INDEX-SCOPE's values once FINISHED. STOPPED: why it did not look at all files."
  directory nested (done 0) (total 0) (entries '()) (skipped '()) (left 0) (stopped nil) (finished nil))

(defun build-note (build)
  "How far BUILD, still running, is."
  (if (plusp (build-total build))
      (format nil "the code index is being built, ~D of ~D files so far" (build-done build) (build-total build))
      "the code index is being built, still listing the files"))

(defun run-index-build (build state)
  "The index thread: one pass over BUILD's directory, its results put in BUILD."
  (let ((index (state-index state)))
    (unwind-protect
         (handler-case
             (multiple-value-bind (entries skipped left)
                 (progn
                   (attach-index-db index state)
                   (index-scope (build-directory build)
                                :state state :keep nil :nested (build-nested build)
                                :gate (lambda ()
                                        (or (build-stopped build)
                                            (unless (heap-headroom-p)
                                              (setf (build-stopped build) "the server's heap has little room"))))
                                :report (lambda (done total)
                                          (progn
                                            (setf (build-done build) done (build-total build) total)
                                            (save-index-batch index state)))))
               (setf (build-entries build) entries (build-skipped build) skipped (build-left build) left))
           (serious-condition (c)
             (setf (build-stopped build) (substitute #\Space #\Newline (princ-to-string c))
                   (build-left build) (max 1 (- (build-total build) (build-done build))))
             (server-log "lisp-mcp: indexing ~A stopped: ~A" (build-directory build) (build-stopped build))))
      (bt2:with-lock-held ((index-lock index))
        (setf (index-builds index) (remove build (index-builds index))))
      (setf (build-finished build) t))
    (save-index state)))

(defun start-index-build (directory nested state)
  "#213: the running build of DIRECTORY, or a new one. Second value: true for a new one."
  (let ((index (state-index state)))
    (bt2:with-lock-held ((index-lock index))
      (let ((running (find-if (lambda (b) (and (equal (build-directory b) directory) (eq (build-nested b) nested)))
                              (index-builds index))))
        (if running
            (values running nil)
            (let* ((build (make-index-build :directory directory :nested nested))
                   (specials (remove-if-not #'boundp *index-thread-specials*))
                   (values (mapcar #'symbol-value specials)))
              ;; the thread needs the lock to take BUILD off the list again
              (bt2:make-thread (lambda () (progv specials values (run-index-build build state)))
                               :name "lisp-mcp index")
              (push build (index-builds index))
              (values build t)))))))

(defun await-index (directory seconds &key (state *state*) (nested t))
  "#213: the INDEX-BUILD of a whole pass over DIRECTORY that began after this
call, or NIL and the running one when there is none within SECONDS. A pass over
an unchanged tree only looks at write dates. Reports its progress as the
call's own, about every 5 %."
  (let ((end (+ (get-internal-real-time) (round (* seconds internal-time-units-per-second)))))
    (loop
      (multiple-value-bind (build started) (start-index-build directory nested state)
        (let ((reported 0))
          (flet ((report ()
                   (let* ((done (build-done build))
                          (total (build-total build))
                          (step (max 1 (floor total 20))))
                     (loop while (or (<= (+ reported step) done) (< reported done total))
                           do (setf reported (min done (+ reported step)))
                              (progress reported total "Indexing ~D/~D" reported total))
                     (when (< reported done)
                       (setf reported done)
                       (progress done total "Indexing ~D/~D" done total)))))
            (loop until (build-finished build)
                  do (when (>= (get-internal-real-time) end)
                       (return-from await-index (values nil build)))
                     (sleep 0.002)
                     (report))
            (report)))
        (when started (return build))))))

(defun wait-for-index-builds (state)
  "Return when no index build of STATE is running."
  (loop while (index-builds (state-index state)) do (sleep 0.005)))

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
  "SUMMARY's package forms read, at their places in PATHNAME. Read again each
time: a tree takes about 25 times its text (lisp-source-protocol#59)."
  (src:read-source (summary-package-text summary) :path (namestring pathname)))

(defun summary-package-infos (pathname summary)
  "The PACKAGE-INFOs of SUMMARY's package forms; read once from their text when
SUMMARY came from the index on disk."
  (when (summary-package-text summary)
    (or (summary-packages summary)
        (setf (summary-packages summary)
              (src:package-infos (package-source pathname summary))))))

(defun entries-package-model (entries)
  "Package model of the package forms in ENTRIES (as INDEX-SCOPE gives them)."
  (let ((model (src:build-package-model '())))
    (loop for (path . s) in entries
          do (dolist (info (summary-package-infos path s))
               (src:add-package-info model info)))
    model))

(defun macro-source (pathname summary)
  "#213: the heads of SUMMARY's &body macros read, after the file's in-package
form: all that learning indentation needs, without reading PATHNAME again. NIL
when there are none; the whole file when it changes package between macros."
  (destructuring-bind (packages package-text macros) (summary-indent-key summary)
    (declare (ignore package-text))
    (let ((bodies (remove-if-not (lambda (head) (search "&BODY" head :test #'char-equal)) macros)))
      (cond ((null bodies) nil)
            ((rest packages) (cached-source pathname))
            (t (src:read-source (format nil "~@[(in-package ~S)~%~]~{(defmacro ~A)~%~}" (first packages) bodies)
                                :path (namestring pathname)))))))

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
           (model (entries-package-model entries)))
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
  "What learning indentation reads of ENTRIES besides their packages
(ENTRIES-PACKAGE-MODEL): the heads of the &body macros."
  (loop for (path . s) in entries
        when (summary-macro-p s)
          append (handler-case (let ((source (macro-source path s))) (and source (list source)))
                   (error () '()))))
