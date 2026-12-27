(defpackage #:lisp-mcp-index-file
  (:use)
  (:import-from #:cl #:nil #:t)
  (:documentation "#93: *PACKAGE* while an index file is read or written: NIL and T
are CL's, any other symbol a file names lands here and nowhere else."))

(in-package #:lisp-mcp)

;;; #93: the code index kept on disk (MAKE-LISP-MCP-SERVER :INDEX-CACHE DIR),
;;; so a restart does not read every file again. One file per root in DIR: a
;;; header form, then one (:file NAME . FIELDS) record per summary, NAME
;;; relative to the root. The file only suggests summaries: ENSURE-SUMMARY
;;; still compares date, size and STABLE-DATE-P with the saved CHECKED, so a
;;; stale file costs reads, never a wrong answer. Written whole (temp file and
;;; rename) after each tool call that changed the index; a file of another
;;; version or Lisp, or one that does not read, is ignored and written again.

(defparameter *index-file-format* 1
  "#93: the layout of an index file; another value in a header voids the file.")

(define-condition index-file-rejected (error)
  ((reason :initarg :reason :reader rejected-index-reason))
  (:report (lambda (c s) (format s "bad index file: ~A" (rejected-index-reason c))))
  (:documentation "#93: an index file that is not one this server wrote. Internal: LOAD-INDEX-FILE
drops the file, no client sees it."))

(defun reject-index-file (control &rest args)
  (error 'index-file-rejected :reason (apply #'format nil control args)))

(defvar *index-file-readtable*
  (let ((rt (copy-readtable nil)))
    ;; no #. #A #S #P #n= in an index file: nothing but lists, strings, integers, keywords
    (set-macro-character #\# (lambda (stream char)
                               (declare (ignore stream char))
                               (reject-index-file "# syntax"))
                         nil rt)
    rt)
  "#93: the standard readtable with # turned off.")

(defun index-lisp ()
  (format nil "~A ~A" (lisp-implementation-type) (lisp-implementation-version)))

(defun index-file-name (directory root)
  "#93: the file in DIRECTORY that keeps the index of ROOT (a directory
namestring): the same on each start of this Lisp, one per root, a type the
index never lists. A name clash is settled by the header's :ROOT."
  (let* ((last (car (last (pathname-directory (pathname root)))))
         (label (if (and (stringp last) (plusp (length last)))
                    (map 'string (lambda (c)
                                   (if (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9) (find c "_-"))
                                       c
                                       #\_))
                         (subseq last 0 (min 40 (length last))))
                    "root")))
    (merge-pathnames (make-pathname :name (format nil "index-~A-~36R" label (sxhash root)) :type "sexp")
                     directory)))

(defun index-root-of (disk key)
  "The root namestring of DISK (longest first) that holds KEY, or NIL."
  (car (find-if (lambda (r) (eql 0 (search (car r) key))) disk)))

;;; Reading

(defun hash-list-vector (list)
  "LIST, ascending fixnums, as a (SIMPLE-ARRAY FIXNUM (*))."
  (unless (and (alexandria:proper-list-p list)
               (every (lambda (x) (typep x 'fixnum)) list)
               (loop for (a b) on list while b always (< a b)))
    (reject-index-file "bad hash list"))
  (coerce list '(simple-array fixnum (*))))

(defun record-summary (record root)
  "→ (key . file-summary) of RECORD, a form read from ROOT's file, every field
checked; signals INDEX-FILE-REJECTED."
  (unless (and (alexandria:proper-list-p record) (eq (first record) :file)
               (stringp (second record)) (evenp (length (cddr record))))
    (reject-index-file "bad record"))
  (let ((name (second record))
        (fields (cddr record)))
    (when (or (zerop (length name)) (search ".." name))
      (reject-index-file "bad name ~S" name))
    (loop for (key) on fields by #'cddr
          unless (member key '(:date :size :checked :symbols :package-symbols :package-text
                               :packages :macros :error :bytes))
            do (reject-index-file "unknown field ~S" key))
    (flet ((field (key type)
             (let ((value (getf fields key)))
               (unless (typep value type) (reject-index-file "bad ~S of ~A" key name))
               value)))
      (let ((packages (field :packages 'list))
            (macros (field :macros 'list))
            (package-text (field :package-text '(or null string))))
        (unless (and (alexandria:proper-list-p packages) (every (lambda (p) (typep p '(or null string))) packages)
                     (alexandria:proper-list-p macros) (every #'stringp macros))
          (reject-index-file "bad packages or macros of ~A" name))
        (cons (concatenate 'string root name)
              (make-file-summary
               :date (field :date '(integer 0)) :size (field :size '(integer 0))
               :checked (field :checked '(integer 0))
               :symbols (hash-list-vector (field :symbols 'list))
               :package-symbols (hash-list-vector (field :package-symbols 'list))
               :package-text package-text :macro-p (and macros t)
               :indent-key (and (or macros package-text) (list packages package-text macros))
               :error (field :error '(or null string))
               :bytes (field :bytes '(integer 0))))))))

(defun read-index-file (file root)
  "→ ((key . file-summary) …) of FILE, ROOT's index file; NIL when there is
none. Nothing in it is evaluated. Signals INDEX-FILE-REJECTED for another
version, Lisp, root or layout, or a bad record, and the reader's and the
file system's conditions."
  (unless (probe-file file)
    (return-from read-index-file '()))
  (let ((text (fs:read-text file)))
    (with-standard-io-syntax
        (let ((*read-eval* nil)
              (*package* (find-package '#:lisp-mcp-index-file))
              (*readtable* *index-file-readtable*))
          (with-input-from-string (in text)
            (let ((header (read in nil in)))
              (unless (and (alexandria:proper-list-p header) (eq (first header) :lisp-mcp-index)
                           (evenp (length (rest header))))
                (reject-index-file "no header"))
              (let ((h (rest header)))
                (unless (and (equal (getf h :version) *version*) (equal (getf h :lisp) (index-lisp))
                             (equal (getf h :root) root) (eql (getf h :format) *index-file-format*)
                             (typep (getf h :count) '(integer 0)))
                  (reject-index-file "header ~S" header))
                (let ((entries (loop for record = (read in nil in)
                                     until (eq record in)
                                     collect (record-summary record root))))
                  (unless (= (length entries) (getf h :count))
                    (reject-index-file "~D of ~D records" (length entries) (getf h :count)))
                  entries))))))))

(defun load-index-file (index file root)
  "#93: install the summaries of FILE, ROOT's index file, into INDEX: all of
them or none. → NIL when the file was there and was not one to trust (it is
logged, never signalled: the index then reads the files), else T."
  (let ((entries (handler-case (read-index-file file root)
                   ((or index-file-rejected reader-error end-of-file stream-error package-error
                        arithmetic-error file-error fs:path-error fs:utf8-decoding-error storage-condition)
                       (e)
                     (server-log "lisp-mcp: index file ~A ignored: ~A" file e)
                     (return-from load-index-file nil)))))
    (loop for (key . summary) in entries do (install-summary index key summary))
    t))

(defun attach-index-files (index state)
  "#93: load each root's index file into INDEX, and keep INDEX on disk from now
on, once; nothing without STATE-INDEX-CACHE. A root whose file was not trusted
is written at the next save. #213: called by the index threads, so that no call
has to wait for it; INDEX-DISK is NIL until then, and nothing is saved."
  (bt2:with-lock-held ((index-save-lock index))
    (unless (index-attached index)
      (when (state-index-cache state)
        (let* ((directory (state-index-cache state))
               (roots (sort (mapcar #'namestring (state-roots state)) #'> :key #'length))
               (disk (mapcar (lambda (r) (cons r (index-file-name directory r))) roots))
               (rejected (loop for (root . file) in disk
                               unless (load-index-file index file root) collect root)))
          ;; set after loading: what was loaded is no change
          (bt2:with-lock-held ((index-lock index))
            (setf (index-disk index) disk
                  (index-dirty index) rejected))
          (trim-index index)))
      (setf (index-attached index) t)))
  index)

;;; Writing

(defun summary-record (name s)
  "The record of summary S, NAME relative to its root; empty fields left out."
  (let ((key (summary-indent-key s)))
    `(:file ,name :date ,(summary-date s) :size ,(summary-size s) :checked ,(summary-checked s)
            ,@(when (plusp (length (summary-symbols s)))
                (list :symbols (coerce (summary-symbols s) 'list)))
            ,@(when (plusp (length (summary-package-symbols s)))
                (list :package-symbols (coerce (summary-package-symbols s) 'list)))
            ,@(when (summary-package-text s) (list :package-text (summary-package-text s)))
            ,@(when (first key) (list :packages (first key)))
            ,@(when (third key) (list :macros (third key)))
            ,@(when (summary-error s) (list :error (summary-error s)))
      :bytes ,(summary-bytes s))))

(defun index-file-text (root records)
  (with-standard-io-syntax
      (let ((*package* (find-package '#:lisp-mcp-index-file))
            ;; SBCL prints a base string readably as #A(…)
            (*print-readably* nil)
            (*print-pretty* nil))
        (with-output-to-string (out)
          (prin1 (list :lisp-mcp-index :version *version* :lisp (index-lisp) :root root
                       :format *index-file-format* :count (length records))
                 out)
          (terpri out)
          (dolist (r records)
            (prin1 r out)
            (terpri out))))))

(defun index-changes (index)
  "→ ((root file (name . summary) …) …) for each root changed since the last
save, its summaries taken under INDEX-LOCK; the roots are clean after."
  (bt2:with-lock-held ((index-lock index))
    (let ((disk (index-disk index))
          (dirty (index-dirty index)))
      (setf (index-dirty index) '())
      (loop for root in dirty
            collect (list* root (cdr (assoc root disk :test #'string=))
                           (loop for key being the hash-keys of (index-files index) using (hash-value s)
                                 when (equal root (index-root-of disk key))
                                   collect (cons (subseq key (length root)) s)))))))

(defun save-index (state)
  "#93: write the index file of each root of STATE whose summaries changed. A
file that cannot be written is logged; the call that changed the index is
not failed."
  (let ((index (let ((cache (state-source-cache state)))
                 (and cache (bt2:with-lock-held ((cache-lock cache)) (cache-index cache))))))
    (when (and index (index-disk index))
      (bt2:with-lock-held ((index-save-lock index))
        (loop for (root file . entries) in (index-changes index)
              for records = (loop for (name . s) in (sort entries #'string< :key #'car)
                                  ;; a summary FORGET-SUMMARY made stale is not kept
                                  when (and (integerp (summary-date s)) (integerp (summary-size s))
                                            (integerp (summary-checked s)))
                                    collect (summary-record name s))
              do (handler-case (fs:write-text file (index-file-text root records) :atomic t)
                   ((or file-error stream-error fs:path-error) (e)
                     (server-log "lisp-mcp: index file ~A not written: ~A" file e))))))))

(defun index-saving-handler (state handler)
  "#93: HANDLER, then STATE's index files written when the call changed the
index, before it returns (also when it signals). #213: not while the index is
being built; the index thread writes them at the end."
  (lambda (args)
    (unwind-protect (funcall handler args)
      (unless (index-builds (state-index state)) (save-index state)))))
