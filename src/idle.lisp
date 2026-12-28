(in-package #:lisp-mcp)

;;; #220: an image nobody has called for a while is written to disk and its
;;; process ends. Its connection stays registered under its name; the next call
;;; on it (FIND-CONNECTION) starts the image again and says so. SERVE-HTTP's
;;; sweeper looks for idle images; the save itself is REPL:REPL-SAVE-IMAGE.
;;;
;;; An entry's SAVED slot is NIL (the image runs), :SAVING, or a SAVED-IMAGE.
;;; Its IMAGE-LOCK is held while an image is written or started. Lock order:
;;; the image lock, then the state lock; never the other way round.
;;;
;;; Next to each image file lies a record (same name, type sexp), so that a
;;; restarted server can offer the image to whoever adopts it.

(defstruct saved-image
  "#220: an image on disk. COMMAND starts it."
  file command backend directory time (octets 0))

(defvar *saved-images-limit* (* 10 1024 1024 1024)
  "#220: octets the saved images of one directory may take. Past it those of
ended sessions go, oldest first; when that is not enough, no more are saved.")

(defvar *saved-image-seconds* (* 7 24 3600)
  "#220: seconds the saved image of an ended session is kept.")

(defvar *save-retry-seconds* 600
  "#220: seconds until an image that could not be saved is looked at again.")

(defparameter *server-thread-names*
  '("slynk" "swank" "main thread" "control-thread" "reader-thread" "repl-thread" "auto-flush-thread"
    "finalizer" "initial" "housekeeping" "listener")
  "What the names of the threads of an idle image start with.")

(defun prepare-image-directory (directory)
  "DIRECTORY for saved images, made when missing, for its owner only: an image
holds whatever its session had in memory."
  (ensure-directories-exist directory)
  (unless (uiop:os-windows-p) (fs:fs-chmod (fs:make-local-filesystem) directory #o700))
  directory)

(defun image-files (directory &optional (type "image"))
  (uiop:directory-files directory (make-pathname :name :wild :type type)))

(defun saved-octets (directory)
  "What the saved images in DIRECTORY take."
  (loop for file in (image-files directory) sum (or (nth-value 1 (path-stat file)) 0)))

(defun size-text (octets)
  (format nil "~D MB" (ceiling octets 1000000)))

(defun delete-saved-image (saved)
  "Delete the files of SAVED."
  (let ((file (saved-image-file saved)))
    (dolist (f (list file (make-pathname :type "sexp" :defaults file)))
      (handler-case (uiop:delete-file-if-exists f)
        (file-error (e) (server-log "saved image not deleted: ~A" e))))))

;;; Records

(defun write-image-record (saved name label endpoint)
  (fs:write-text (make-pathname :type "sexp" :defaults (saved-image-file saved))
                 (with-standard-io-syntax
                     (prin1-to-string (list :lisp-mcp-image 1 :name name :session label :endpoint endpoint
                                            :backend (saved-image-backend saved)
                                            :directory (uiop:native-namestring (saved-image-directory saved))
                                            :command (saved-image-command saved) :time (saved-image-time saved))))
                 :atomic t))

(defun read-image-record (file)
  "→ the plist of the record FILE; NIL when it is not one or its image is gone."
  (let ((record (handler-case
                    (with-standard-io-syntax
                        (let ((*read-eval* nil)) (values (read-from-string (fs:read-text file)))))
                  ((or reader-error end-of-file file-error fs:path-error package-error) () nil))))
    (and (alexandria:proper-list-p record) (evenp (length record))
         (eql (getf record :lisp-mcp-image) 1)
         (every #'stringp (list (getf record :name) (getf record :session) (getf record :endpoint)
                                (getf record :backend) (getf record :directory)))
         (integerp (getf record :time))
         (let ((command (getf record :command)))
           (and (consp command) (alexandria:proper-list-p command) (every #'stringp command)))
         (probe-file (make-pathname :type "image" :defaults file))
         record)))

(defun offer-saved-images (state directory endpoint)
  "Register the images an earlier server left in DIRECTORY for ENDPOINT, each in
a session of its own that has ended: repl-list shows them, adopt takes one."
  (dolist (file (image-files directory "sexp"))
    (alexandria:when-let ((record (read-image-record file)))
      (when (string= (getf record :endpoint) endpoint)
        (let* ((image (make-pathname :type "image" :defaults file))
               (name (getf record :name))
               (started-in (uiop:parse-native-namestring (getf record :directory)))
               (space (find-space state (format nil "saved ~A" (pathname-name file)) :create t)))
          (setf (space-ended space) t
                (space-last-seen space) (getf record :time))
          (bt2:with-lock-held ((state-lock state))
            (setf (gethash name (space-entries space))
                  (make-connection-entry
                   :name name :last-used (getf record :time) :origin (cons (getf record :backend) started-in)
                   :saved (make-saved-image :file image :command (getf record :command)
                                            :backend (getf record :backend) :directory started-in
                                            :time (getf record :time)
                                            :octets (or (nth-value 1 (path-stat image)) 0)))
                  (space-default space) name)))))))

;;; Saving

(defun foreign-threads (conn)
  "Names of the threads of CONN's image that are not its server's: a save would
end them."
  (loop for thread in (repl:repl-list-threads conn)
        for name = (or (repl:thread-info-name thread) "")
        unless (some (lambda (known) (alexandria:starts-with-subseq known name :test #'char-equal)) *server-thread-names*)
          collect name))

(defun unsaved-reason (conn directory)
  "Why the idle image of CONN stays in memory, or NIL."
  (cond ((not (member :save-image (repl:repl-capabilities conn))) "it cannot be saved")
        ((repl:repl-debugger-state conn) "it is in the debugger")
        ((>= (saved-octets directory) *saved-images-limit*) "the saved images take all the room they may")
        (t (alexandria:when-let ((threads (foreign-threads conn)))
             (format nil "it runs threads (~{~A~^, ~})" threads)))))

(defun new-image-file (directory name)
  (let ((safe (substitute-if-not #\_ (lambda (c) (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9) (find c "_-")))
                                 (subseq name 0 (min 40 (length name))))))
    (loop for file = (merge-pathnames (make-pathname :name (format nil "~A-~36R-~36R" safe (get-universal-time) (random (expt 36 6)))
                                                     :type "image")
                                      directory)
          unless (probe-file file) return file)))

(defun claim-idle-entry (entry seconds state)
  "Mark ENTRY :SAVING when its image has been idle for SECONDS; from then on
FIND-CONNECTION waits for the save. → its connection, or NIL."
  (bt2:with-lock-held ((state-lock state))
    (let ((now (get-universal-time)))
      (when (and (null (entry-saved entry)) (null (entry-dead entry)) (entry-origin entry)
                 (>= now (entry-retry-at entry))
                 (> (- now (entry-last-used entry)) seconds))
        (setf (entry-saved entry) :saving)
        (entry-connection entry)))))

(defun forget-channels (conn state)
  "Drop the channels of CONN from the current session space."
  (bt2:with-lock-held ((state-lock state))
    (loop for name in (loop for k being the hash-keys of (state-channels state) using (hash-value ch)
                            when (eq (repl:repl-channel-connection ch) conn) collect k)
          do (remhash name (state-channels state)))))

(defun write-idle-image (entry conn directory endpoint label)
  "Write ENTRY's image (CONN) to DIRECTORY unless something speaks against it. →
(values its SAVED-IMAGE or NIL, why the connection is dead now or NIL)."
  (let ((name (entry-name entry)))
    (handler-case
        (alexandria:if-let ((reason (unsaved-reason conn directory)))
          (progn (server-log "idle image ~A of ~A stays in memory: ~A" name label reason) nil)
          (let* ((file (new-image-file directory name))
                 (command (repl:repl-save-image conn file))
                 (saved (make-saved-image :file file :command command
                                          :backend (car (entry-origin entry)) :directory (cdr (entry-origin entry))
                                          :time (get-universal-time) :octets (or (nth-value 1 (path-stat file)) 0))))
            ;; without its record the image is only lost to a later server
            (handler-case (write-image-record saved name label endpoint)
              ((or file-error stream-error fs:path-error) (e) (server-log "no record of saved image ~A: ~A" name e)))
            (server-log "idle image ~A of ~A written to disk (~A)" name label (size-text (saved-image-octets saved)))
            saved))
      (repl:repl-save-error (e)
        (server-log "idle image ~A of ~A not saved: ~A" name label e)
        (values nil (and (not (repl:repl-save-error-image-running-p e)) "it ended while it was written to disk")))
      (repl:repl-error (e)
        (server-log "idle image ~A of ~A not saved: ~A" name label e)
        nil))))

(defun save-idle-image (entry seconds state directory endpoint label)
  "Write ENTRY's image to DIRECTORY when it was idle for SECONDS. LABEL is its
session's. → its SAVED-IMAGE, or NIL."
  (bt2:with-lock-held ((entry-image-lock entry))
    (alexandria:when-let ((conn (claim-idle-entry entry seconds state)))
      (let ((saved nil) (dead nil))
        (unwind-protect (setf (values saved dead) (write-idle-image entry conn directory endpoint label))
          (bt2:with-lock-held ((state-lock state))
            (setf (entry-saved entry) saved
                  (entry-retry-at entry) (+ (get-universal-time) *save-retry-seconds*))))
        (when dead (connection-died (entry-name entry) conn dead :state state))
        (when saved (forget-channels conn state))
        saved))))

(defun space-entry-list (space state)
  (bt2:with-lock-held ((state-lock state))
    (alexandria:hash-table-values (space-entries space))))

(defun discard-saved-entry (entry state)
  "Delete the image ENTRY of the current session has on disk, and the entry. →
true, or NIL when it was started again meanwhile."
  (bt2:with-lock-held ((entry-image-lock entry))
    (let ((saved (entry-saved entry)))
      (when (saved-image-p saved)
        (delete-saved-image saved)
        (remove-connection (entry-name entry) :state state)
        t))))

(defun prune-saved-images (state directory)
  "Drop the saved images of ended sessions that are too old, and the oldest
while DIRECTORY holds more than *SAVED-IMAGES-LIMIT*."
  (let ((candidates (loop for space in (all-spaces state)
                          unless (space-live-p space :state state)
                            append (loop for entry in (space-entry-list space state)
                                         for saved = (entry-saved entry)
                                         when (saved-image-p saved)
                                           collect (list (saved-image-time saved) entry space))))
        (now (get-universal-time)))
    (loop for (time entry space) in (sort candidates #'< :key #'first)
          when (or (> (- now time) *saved-image-seconds*)
                   (>= (saved-octets directory) *saved-images-limit*))
            do (let ((*space* space))
                 (when (discard-saved-entry entry state)
                   (server-log "saved image ~A of ended session ~A deleted" (entry-name entry) (space-label space)))))))

(defun sweep-idle-images (state seconds directory endpoint)
  "Save the images of STATE that no call has used for SECONDS."
  (let ((busy (busy-connections state)))
    (dolist (space (all-spaces state))
      (let ((*space* space))
        (dolist (entry (space-entry-list space state))
          (if (and (entry-connection entry) (member (entry-connection entry) busy))
              (note-entry-used entry state)
              (save-idle-image entry seconds state directory endpoint (space-label space)))))))
  (prune-saved-images state directory))

;;; Starting again

(defun resume-image (entry state)
  "The connection of ENTRY, its image started again when it is on disk. A save
that is under way is waited for."
  (bt2:with-lock-held ((entry-image-lock entry))
    (let ((saved (entry-saved entry)) (name (entry-name entry)))
      (when (saved-image-p saved)
        (let* ((directory (or (uiop:directory-exists-p (saved-image-directory saved)) (state-root state)))
               (conn (handler-case (repl:repl-spawn (backend-named (saved-image-backend saved))
                                                    :command (saved-image-command saved) :directory directory)
                       (repl:repl-error (e)
                         (bad-argument "~A was idle and is on disk, but its image did not start: ~A~%Call again, or repl-disconnect to drop it." name e)))))
          (bt2:with-lock-held ((state-lock state))
            (setf (entry-connection entry) conn
                  (entry-saved entry) nil
                  (entry-last-used entry) (get-universal-time)
                  (entry-retry-at entry) 0
                  (entry-note entry) (format nil "~A was idle and had been on disk for ~A (~A); it was started again for this call. Definitions and variables are as they were. Threads, open files, sockets, channels and inspectors are gone."
                                             name (idle-text (- (get-universal-time) (saved-image-time saved)))
                                             (size-text (saved-image-octets saved)))))
          (watch-connection name conn)
          (note-connection name conn :state state)
          (delete-saved-image saved)))
      (entry-connection entry))))

(defun take-image-notes (state)
  "What the calls of this session have to be told about images started again."
  (bt2:with-lock-held ((state-lock state))
    (loop for entry being the hash-values of (state-entries state)
          when (entry-note entry) collect (shiftf (entry-note entry) nil))))

(defun noting-handler (handler)
  "HANDLER, its text after a line for each image that was started again."
  (lambda (args)
    (multiple-value-bind (text blocks) (funcall handler args)
      (values (alexandria:if-let ((notes (and (stringp text) (take-image-notes *state*))))
                (format nil "~{~A~%~}~A" notes text)
                text)
              blocks))))

;;; What the tools need of an entry on disk

(defun saved-entry (name &key (state *state*))
  "The entry NAME of the current session when its image is on disk, or NIL."
  (bt2:with-lock-held ((state-lock state))
    (alexandria:when-let ((entry (gethash name (state-entries state))))
      (and (saved-image-p (entry-saved entry)) entry))))

(defun saved-text (name &key (state *state*))
  "What repl-list says of connection NAME when its image is on disk or on its way
there, or NIL."
  (multiple-value-bind (saved used)
      (bt2:with-lock-held ((state-lock state))
        (alexandria:when-let ((entry (gethash name (state-entries state))))
          (values (entry-saved entry) (entry-last-used entry))))
    (cond ((saved-image-p saved)
           (format nil "~A: on disk (~A), idle ~A. The next call on it starts it again.~%" name
                   (size-text (saved-image-octets saved)) (idle-text (- (get-universal-time) used))))
          (saved (format nil "~A: idle, being written to disk. The next call on it starts it again.~%" name)))))
