(in-package #:lisp-mcp)

;;; Parsed sources are cached by file: a file is re-read only when its write
;;; date or length changed. The package model and the indentation learned
;;; from project macros are rebuilt only when some source changed.

(defvar *source-cache-limit* (* 4 1024 1024)
  "#82: source bytes (file lengths) the parsed-source cache keeps. Parsed, a
byte takes about 25 bytes of heap, so the default holds some 100 MB (400 MB
before 0.36.0, #213). Past it the least recently used files are dropped (and
read again when asked for).")

(defclass source-cache ()
  ((entries :initform (make-hash-table :test #'equal) :reader cache-entries
            :documentation "Namestring → (write-date length parsed-source last-use).")
   (bytes :initform 0 :accessor cache-bytes
          :documentation "#82: sum of the lengths of the cached files.")
   (clock :initform 0 :accessor cache-clock
          :documentation "#82: a counter for last-use, the eviction order.")
   (generation :initform 0 :accessor cache-generation
               :documentation "Incremented whenever a cached source is replaced.")
   (model :initform nil :accessor cache-model
          :documentation "(generation file-names package-model) for the last project model.")
   (indentation-generation :initform nil :accessor cache-indentation-generation
                           :documentation "(generation scope) the indentation was learned for.")
   (lock :initform (bt2:make-lock :name "lisp-mcp source cache") :reader cache-lock)
   (index :initform nil :accessor cache-index
          :documentation "#91: the CODE-INDEX (index.lisp), made when first used.")))

(defun state-cache (&optional (state *state*))
  (or (state-source-cache state)
      ;; #90: tool calls run at once; make one cache, not one per first caller
      (bt2:with-lock-held ((state-lock state))
        (or (state-source-cache state)
            (setf (state-source-cache state) (make-instance 'source-cache))))))

(defun source-features (&optional (features *features*))
  "#209: the features the source tools read #+ and #- with: SBCL's, the Lisp
REPL-SPAWN starts by default, whichever Lisp hosts the server. On SBCL
FEATURES itself."
  (if (member :sbcl features)
      features
      (union '(:sbcl :sb-thread :sb-unicode :sb-package-locks)
             (remove-if (lambda (f) (uiop:string-prefix-p "MISER" (string f))) features))))

(defun cached-source (pathname &key (state *state*) (keep t))
  "Parsed source of PATHNAME, re-read only when the file changed. #91: its
write date and size come from one stat, and a file read in the second it
was written is read again (a later write that second keeps its date).
KEEP NIL reads a file that is not cached without caching it: a scan of the
whole root does not push out the files edits work on."
  (let* ((cache (state-cache state))
         (key (namestring pathname))
         (now (get-universal-time)))
    (multiple-value-bind (date length) (path-stat pathname)
      (bt2:with-lock-held ((cache-lock cache))
        (let ((entry (gethash key (cache-entries cache))))
          (destructuring-bind (&optional old-date old-length parsed tick checked) entry
            (declare (ignore tick))
            (when (and parsed date (eql old-date date) (eql old-length length) (stable-date-p date checked))
              (setf (fourth entry) (incf (cache-clock cache)))
              (return-from cached-source parsed)))))
      (let ((fresh (src:read-source-file pathname)))
        (when *files-read* (push key (first *files-read*)))
        (when keep
          (bt2:with-lock-held ((cache-lock cache))
            (drop-entry-locked cache key)
            (setf (gethash key (cache-entries cache))
                  (list date (or length 0) fresh (incf (cache-clock cache)) now))
            (incf (cache-bytes cache) (or length 0))
            (incf (cache-generation cache))
            (trim-cache-locked cache)))
        fresh))))

(defun drop-entry-locked (cache key)
  "Remove KEY's entry; CACHE-LOCK is held. → true when there was one."
  (let ((entry (gethash key (cache-entries cache))))
    (when entry
      (decf (cache-bytes cache) (second entry))
      (remhash key (cache-entries cache))
      t)))

(defun trim-cache-locked (cache)
  "#82: drop the least recently used entries past *SOURCE-CACHE-LIMIT* (the
newest stays whatever its size); CACHE-LOCK is held. The package model goes
with them: it holds the sources it was built from."
  (loop while (and (> (cache-bytes cache) *source-cache-limit*)
                   (> (hash-table-count (cache-entries cache)) 1))
        do (let ((oldest nil) (tick nil))
             (maphash (lambda (key entry)
                        (when (or (null tick) (< (fourth entry) tick))
                          (setf oldest key tick (fourth entry))))
                      (cache-entries cache))
             (drop-entry-locked cache oldest)
             (setf (cache-model cache) nil))))

(defun prune-cache (directory listed &key (state *state*))
  "#82: drop the entries under DIRECTORY that are not in LISTED (namestrings
of the files there now): files deleted or moved, a removed worktree."
  (let* ((cache (state-cache state))
         (prefix (namestring directory))
         (present (make-hash-table :test #'equal)))
    (dolist (name listed) (setf (gethash name present) t))
    (bt2:with-lock-held ((cache-lock cache))
      (let ((gone (loop for key being the hash-keys of (cache-entries cache)
                        when (and (eql 0 (search prefix key)) (not (gethash key present)))
                          collect key)))
        (when gone
          (dolist (key gone) (drop-entry-locked cache key))
          (incf (cache-generation cache)))))))

(defun forget-source (pathname &key (state *state*))
  "Drop PATHNAME from the cache, and make its index summary stale (after this
server wrote it)."
  (let ((cache (state-cache state)))
    (bt2:with-lock-held ((cache-lock cache))
      (when (drop-entry-locked cache (namestring pathname))
        (incf (cache-generation cache))))
    (forget-summary pathname :state state)))

(defun project-model (sources &key (state *state*))
  "Package model of SOURCES, reused while no source changed."
  (let* ((cache (state-cache state))
         (names (mapcar (lambda (ps) (namestring (src:parsed-source-path ps))) sources)))
    (bt2:with-lock-held ((cache-lock cache))
      (destructuring-bind (&optional generation old-names model) (cache-model cache)
        (if (and model (eql generation (cache-generation cache)) (equal names old-names))
            model
            (let ((fresh (src:build-package-model sources)))
              (setf (cache-model cache) (list (cache-generation cache) names fresh))
              fresh))))))
