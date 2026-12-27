(in-package #:lisp-mcp)

;;; #93, #217: the code index kept on disk (MAKE-LISP-MCP-SERVER :INDEX-CACHE
;;; DIR), so a restart does not read every file again. One SQLite database per
;;; root in DIR, one row per file. A row only suggests a summary:
;;; ENSURE-SUMMARY still compares date, size and STABLE-DATE-P with the saved
;;; CHECKED, so an old row costs a read, never a wrong answer. STAMP says what
;;; made the row; rows of another lisp-mcp, Lisp or root are not looked at. Only
;;; the rows of changed files are written. The database is open only while it is
;;; used: nothing to close with the server, and several servers can share it.

(defparameter *index-db-version* 1
  "#217: the table's layout (PRAGMA user_version); a database with another one
starts empty.")

(defvar *index-save-batch* 500
  "#217: changed summaries an index thread collects before it writes them.")

(defparameter *index-db-columns*
  "name, date, size, checked, symbols, package_symbols, package_text, packages, macros, error, bytes")

(define-condition index-row-rejected (error)
  ((reason :initarg :reason :reader index-row-rejected-reason))
  (:documentation "#93: a row that this server did not write. Internal: LOAD-INDEX-DB handles it.")
  (:report (lambda (c s) (format s "not a row of this index: ~A" (index-row-rejected-reason c)))))

(defun reject-index-row (control &rest args)
  (error 'index-row-rejected :reason (apply #'format nil control args)))

(defun index-stamp (root)
  "What makes a row one of this server's: symbol hashes are SXHASH."
  (format nil "lisp-mcp ~A ~A ~A ~A" *version* (lisp-implementation-type) (lisp-implementation-version) root))

(defun index-db-name (directory root)
  "#93: the database in DIRECTORY that keeps the index of ROOT (a directory
namestring): the same on each start of this Lisp, one per root, a type the
index never lists. Roots with the same name are told apart by INDEX-STAMP."
  (let* ((last (car (last (pathname-directory (pathname root)))))
         (label (if (and (stringp last) (plusp (length last)))
                    (map 'string (lambda (c)
                                   (if (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9) (find c "_-"))
                                       c
                                       #\_))
                         (subseq last 0 (min 40 (length last))))
                    "root")))
    (merge-pathnames (make-pathname :name (format nil "index-~A-~36R" label (sxhash root)) :type "sqlite")
                     directory)))

(defun index-root-of (disk key)
  "The root namestring of DISK (longest first) that holds KEY, or NIL."
  (car (find-if (lambda (r) (eql 0 (search (car r) key))) disk)))

;;; The database

(defun index-query (db sql &rest params)
  "The rows of SQL on DB, plists."
  (let ((result (sql:execute db sql params)))
    (unwind-protect (sql:fetch-all result)
      (sql:close-result result))))

(defun ensure-index-table (db)
  (flet ((current-p ()
           (eql (second (first (index-query db "PRAGMA user_version"))) *index-db-version*)))
    (unless (current-p)
      (sql:with-transaction (db :mode :immediate)
        ;; another server may have made it by now
        (unless (current-p)
          (index-query db "DROP TABLE IF EXISTS file")
          (index-query db "CREATE TABLE file (id INTEGER PRIMARY KEY, name TEXT NOT NULL UNIQUE, stamp TEXT NOT NULL, date INTEGER, size INTEGER, checked INTEGER, symbols BLOB, package_symbols BLOB, package_text TEXT, packages TEXT, macros TEXT, error TEXT, bytes INTEGER)")
          (index-query db (format nil "PRAGMA user_version = ~D" *index-db-version*)))))))

(defun call-with-index-db (file function)
  "Call FUNCTION on a connection to the database FILE, made when missing."
  (ensure-directories-exist file)
  (sql:with-connection (db :driver :sqlite3 :database-name file)
    (index-query db "PRAGMA busy_timeout = 5000")
    ;; losing the last write in a power cut costs reads
    (index-query db "PRAGMA synchronous = NORMAL")
    (ensure-index-table db)
    (funcall function db)))

(defmacro with-index-db ((db file) &body body)
  `(call-with-index-db ,file (lambda (,db) ,@body)))

;;; Rows

(defun hashes-octets (hashes)
  "HASHES, fixnums that are not negative, as 8 octets each, low one first."
  (declare (type (simple-array fixnum (*)) hashes))
  (let ((octets (make-array (* 8 (length hashes)) :element-type '(unsigned-byte 8))))
    (dotimes (i (length hashes) octets)
      (let ((hash (aref hashes i)))
        (declare (type (and fixnum unsigned-byte) hash))
        (dotimes (j 8)
          (setf (aref octets (+ (* 8 i) j)) (ldb (byte 8 (* 8 j)) hash)))))))

(defun octets-hashes (octets)
  "HASHES-OCTETS undone; NIL (no hashes) gives an empty vector."
  (unless (typep octets '(or null (vector (unsigned-byte 8)))) (reject-index-row "bad hashes"))
  (multiple-value-bind (count rest) (floor (length octets) 8)
    (unless (zerop rest) (reject-index-row "bad hashes"))
    (let ((hashes (make-array count :element-type 'fixnum))
          (last -1))
      (dotimes (i count hashes)
        (let ((hash 0))
          (dotimes (j 8)
            (setf hash (logior hash (ash (aref octets (+ (* 8 i) j)) (* 8 j)))))
          ;; MENTIONS-P searches by halves
          (unless (and (typep hash 'fixnum) (> hash last)) (reject-index-row "bad hashes"))
          (setf (aref hashes i) hash last hash))))))

(defun strings-json (strings)
  "STRINGS (NIL stands for no name) as a JSON array; NIL for none."
  (and strings (json-protocol:encode (map 'vector (lambda (s) (or s :null)) strings))))

(defun json-strings (text)
  (when text
    (let ((value (handler-case (json-protocol:decode text)
                   (error (e) (reject-index-row "~A" e)))))
      (unless (and (vectorp value) (not (stringp value))) (reject-index-row "no array"))
      (map 'list (lambda (s)
                   (cond ((stringp s) s)
                         ((member s '(nil :null)) nil)
                         (t (reject-index-row "no string"))))
           value))))

(defun summary-row (name stamp s)
  "The values of summary S's row, in *INDEX-DB-COLUMNS*' order, then STAMP."
  (let ((key (summary-indent-key s)))
    (list name (summary-date s) (summary-size s) (summary-checked s)
          (hashes-octets (summary-symbols s)) (hashes-octets (summary-package-symbols s))
          (summary-package-text s) (strings-json (first key)) (strings-json (third key))
          (summary-error s) (summary-bytes s) stamp)))

(defun row-summary (row)
  "The FILE-SUMMARY of ROW, a plist, every column checked; signals INDEX-ROW-REJECTED."
  (flet ((column (key type)
           (let ((value (getf row key)))
             (unless (typep value type) (reject-index-row "bad ~(~A~) of ~A" key (getf row :name)))
             value)))
    (let ((packages (json-strings (column :packages '(or null string))))
          (macros (json-strings (column :macros '(or null string))))
          (package-text (column :package_text '(or null string))))
      (make-file-summary
       :date (column :date '(integer 0)) :size (column :size '(integer 0))
       :checked (column :checked '(integer 0))
       :symbols (octets-hashes (getf row :symbols))
       :package-symbols (octets-hashes (getf row :package_symbols))
       :package-text package-text :macro-p (and macros t)
       :indent-key (and (or macros package-text) (list packages package-text macros))
       :error (column :error '(or null string))
       :bytes (column :bytes '(integer 0))))))

;;; Reading

(defun map-index-rows (function db root)
  "Call FUNCTION on the name and summary of each row of ROOT, some at a time,
until it returns true. → true when it did."
  (loop with stamp = (index-stamp root)
        with sql = (format nil "SELECT id, ~A FROM file WHERE stamp = ? AND id > ? ORDER BY id LIMIT 200"
                           *index-db-columns*)
        with id = 0
        for rows = (index-query db sql stamp id)
        while rows
        do (dolist (row rows)
             (let ((name (getf row :name)))
               (setf id (getf row :id))
               (unless (and (stringp name) (plusp (length name)) (not (search ".." name)))
                 (reject-index-row "bad name ~S" name))
               (when (funcall function name (row-summary row))
                 (return-from map-index-rows t))))))

(defun load-index-db (index file root)
  "#93: install the summaries of FILE, ROOT's database, into INDEX, up to
*CODE-INDEX-LIMIT*; files INDEX knows already keep theirs. A database that is
not one to trust is logged, never signalled, and removed: the index then reads
the files. One that is only busy stays."
  (handler-case
      (with-index-db (db file)
        (when (map-index-rows (lambda (name summary)
                                (let ((key (concatenate 'string root name)))
                                  (unless (bt2:with-lock-held ((index-lock index)) (gethash key (index-files index)))
                                    (install-summary index key summary)))
                                (> (index-bytes index) *code-index-limit*))
                              db root)
          (setf (index-evicted-p index) t))
        (index-query db "DELETE FROM file WHERE stamp <> ?" (index-stamp root)))
    (sql:sql-busy-error (e)
      (server-log "lisp-mcp: index ~A not read: ~A" file e))
    ((or sql:sql-error index-row-rejected file-error stream-error fs:path-error storage-condition) (e)
      (server-log "lisp-mcp: index ~A dropped: ~A" file e)
      (ignore-errors (uiop:delete-file-if-exists file)))))

(defun attach-index-db (index state)
  "#93: load each root's database into INDEX, and keep INDEX on disk from now
on, once; nothing without STATE-INDEX-CACHE. #213: called by the index threads,
so that no call has to wait for it; INDEX-DISK is NIL until then, and nothing
is saved."
  (bt2:with-lock-held ((index-save-lock index))
    (unless (index-attached index)
      (when (state-index-cache state)
        (let* ((directory (state-index-cache state))
               (roots (sort (mapcar #'namestring (state-roots state)) #'> :key #'length))
               (disk (mapcar (lambda (r) (cons r (index-db-name directory r))) roots))
               (known (bt2:with-lock-held ((index-lock index))
                        (alexandria:hash-table-keys (index-files index)))))
          (loop for (root . file) in disk do (load-index-db index file root))
          ;; set after loading: what was loaded is no change
          (bt2:with-lock-held ((index-lock index))
            (setf (index-disk index) disk)
            (dolist (key known) (note-index-change index key)))))
      (setf (index-attached index) t)))
  index)

(defun stored-summary (index key)
  "#217: the summary of KEY's row, for one INDEX dropped to stay within its
limit; NIL when there is none or it cannot be read."
  (alexandria:when-let ((root (and (index-evicted-p index) (index-root-of (index-disk index) key))))
    (handler-case
        (bt2:with-lock-held ((index-save-lock index))
          (with-index-db (db (cdr (assoc root (index-disk index) :test #'string=)))
            (alexandria:when-let ((row (first (index-query db (format nil "SELECT ~A FROM file WHERE name = ? AND stamp = ?"
                                                                      *index-db-columns*)
                                                           (subseq key (length root)) (index-stamp root)))))
              (row-summary row))))
      ((or sql:sql-error index-row-rejected file-error stream-error fs:path-error) (e)
        (server-log "lisp-mcp: index row of ~A not read: ~A" key e)
        nil))))

;;; Writing

(defun index-changes (index)
  "→ ((root file (name . summary) …) …) for the summaries changed since the
last save, NIL for one that is gone; none are changed after."
  (bt2:with-lock-held ((index-lock index))
    (let ((changes '()))
      (loop for key being the hash-keys of (index-dirty index)
            for root = (index-root-of (index-disk index) key)
            when root
              do (push (cons (subseq key (length root)) (gethash key (index-files index)))
                       (alexandria:assoc-value changes root :test #'string=)))
      (clrhash (index-dirty index))
      (loop for (root . entries) in changes
            collect (list* root (cdr (assoc root (index-disk index) :test #'string=)) entries)))))

(defun write-index-rows (db root entries)
  "Put each (name . summary) of ENTRIES in ROOT's database DB, in one
transaction; a name with no summary, or one FORGET-SUMMARY made stale, loses
its row."
  (let ((stamp (index-stamp root))
        (insert (format nil "INSERT OR REPLACE INTO file (~A, stamp) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
                        *index-db-columns*)))
    (sql:with-transaction (db :mode :immediate)
      (loop for (name . s) in entries
            do (if (and s (integerp (summary-date s)) (integerp (summary-size s)) (integerp (summary-checked s)))
                   (apply #'index-query db insert (summary-row name stamp s))
                   (index-query db "DELETE FROM file WHERE name = ?" name))))))

(defun save-index (state)
  "#93: write the changed summaries of STATE's index to its roots' databases. A
failed write is logged and not tried again: the files are read once more
after a restart. The call that changed the index is not failed."
  (let ((index (let ((cache (state-source-cache state)))
                 (and cache (bt2:with-lock-held ((cache-lock cache)) (cache-index cache))))))
    (when (and index (index-disk index))
      (bt2:with-lock-held ((index-save-lock index))
        (loop for (root file . entries) in (index-changes index)
              do (handler-case (with-index-db (db file) (write-index-rows db root entries))
                   ((or sql:sql-error file-error stream-error fs:path-error) (e)
                     (server-log "lisp-mcp: index ~A not written: ~A" file e))))))))

(defun save-index-batch (index state)
  "#217: SAVE-INDEX when *INDEX-SAVE-BATCH* summaries wait for it."
  (when (>= (hash-table-count (index-dirty index)) *index-save-batch*)
    (save-index state)))

(defun index-saving-handler (state handler)
  "#93: HANDLER, then STATE's changed summaries written when the call changed
the index, before it returns (also when it signals). #213: not while the index
is being built; the index thread writes them."
  (lambda (args)
    (unwind-protect (funcall handler args)
      (unless (index-builds (state-index state)) (save-index state)))))
