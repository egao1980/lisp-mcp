(in-package #:lisp-mcp)

;;; #109: inspector handles. An image has one inspector per connection, so an
;;; inspect sequence spread over several requests (inspect, inspect-part,
;;; inspect-back) could interleave with another client's. Each call that opens
;;; a view returns a handle (i1, i2, ...); inspect-part, inspect-action and
;;; inspect-back take it. A call with a handle runs under the connection's turn:
;;; when another handle moved the inspector since, the handle's view is built
;;; again first (its root, then the parts it took), so the call acts on the view
;;; that handle last showed. Calls without a handle act on the current view.

(define-condition inspector-gone (lisp-mcp-error)
  ((id :initarg :id :reader inspector-gone-id)
   (reason :initarg :reason :reader inspector-gone-reason))
  (:report (lambda (c s)
             (format s "Inspector ~A ~A; call inspect again"
                     (inspector-gone-id c) (inspector-gone-reason c)))))

(defstruct (inspector-handle (:constructor make-inspector-handle (id connection root)))
  (id "" :type string)
  connection
  (root nil :type function)
  (path '() :type list)
  (replayable t))

(defvar *inspector-lock* (bt2:make-lock :name "lisp-mcp inspectors"))
(defvar *inspector-handles* (make-hash-table :test 'equal) "Handle id → INSPECTOR-HANDLE.")
(defvar *inspector-order* '() "Handle ids, newest first.")
(defvar *inspector-owners* (make-hash-table :test 'eq) "Connection → the handle its inspector shows.")
(defvar *inspector-counter* 0)
(defparameter *inspector-handles-kept* 64 "Older handles are forgotten.")

(defun inspector-owner (conn)
  (bt2:with-lock-held (*inspector-lock*) (gethash conn *inspector-owners*)))

(defun set-inspector-owner (conn handle)
  (bt2:with-lock-held (*inspector-lock*)
    (if handle
        (setf (gethash conn *inspector-owners*) handle)
        (remhash conn *inspector-owners*))))

(defun new-inspector-handle (conn root)
  "A handle for the view ROOT (→ INSPECTOR-VIEW) opened on CONN; it owns CONN's inspector."
  (let ((live (all-connections *state*)))
    (bt2:with-lock-held (*inspector-lock*)
      (let* ((id (format nil "i~D" (incf *inspector-counter*)))
             (handle (make-inspector-handle id conn root)))
        (setf (gethash id *inspector-handles*) handle
              (gethash conn *inspector-owners*) handle)
        (push id *inspector-order*)
        (dolist (old (nthcdr *inspector-handles-kept* *inspector-order*))
          (remhash old *inspector-handles*))
        (when (nthcdr *inspector-handles-kept* *inspector-order*)
          (setf *inspector-order* (subseq *inspector-order* 0 *inspector-handles-kept*)))
        ;; connections that are gone keep no inspector
        (loop for c being the hash-keys of *inspector-owners*
              unless (member c live) do (remhash c *inspector-owners*))
        (loop for k being the hash-keys of *inspector-handles* using (hash-value h)
              unless (member (inspector-handle-connection h) live) do (remhash k *inspector-handles*))
        handle))))

(defun find-inspector-handle (id conn)
  (let ((handle (bt2:with-lock-held (*inspector-lock*) (gethash id *inspector-handles*))))
    (cond ((null handle) (error 'inspector-gone :id id :reason "is unknown or forgotten"))
          ((not (eq (inspector-handle-connection handle) conn))
           (bad-argument "Inspector ~A belongs to another connection" id))
          (t handle))))

(defun open-inspector (conn root)
  "Open a view with ROOT (→ INSPECTOR-VIEW, or a DEBUGGER-STATE) under CONN's
turn. → the result, and a handle when it is a view."
  (repl:with-repl-turn (conn)
    (let ((view (funcall root)))
      (if (typep view 'repl:inspector-view)
          (values view (new-inspector-handle conn root))
          (values view nil)))))

(defun inspect-code-root (conn code keys)
  "Root for inspecting CODE. A Lisp image evaluates it once and keeps the value
(a result id), so the view can be built again without running CODE again;
other runtimes run CODE again."
  (if (lisp-connection-p conn)
      (let ((result nil))
        (lambda ()
          (if result
              (repl:repl-inspect-result conn result 0)
              (let ((r (apply #'repl:repl-eval conn code keys)))
                (if (typep r 'repl:eval-result)
                    (progn (setf result r) (repl:repl-inspect-result conn r 0))
                    r)))))
      (lambda () (apply #'repl:repl-inspect conn code keys))))

(defun restore-inspector (handle)
  "Build HANDLE's view again in its connection's inspector: root, then its parts."
  (let ((conn (inspector-handle-connection handle)))
    (unless (inspector-handle-replayable handle)
      (error 'inspector-gone :id (inspector-handle-id handle)
                             :reason "was replaced by another view after an inspect-action"))
    (flet ((view-or-gone (v)
             (unless (typep v 'repl:inspector-view)
               (error 'inspector-gone :id (inspector-handle-id handle)
                                      :reason "cannot be built again (its root is gone)"))
             v))
      (view-or-gone (funcall (inspector-handle-root handle)))
      (dolist (index (reverse (inspector-handle-path handle)))
        (view-or-gone (repl:repl-inspect-part conn index)))
      (set-inspector-owner conn handle))))

(defun image-wide-inspector-p (conn)
  "#111: Swank keeps one inspector for the whole image (Slynk one per
connection), so another connection to it, of this server or another, may have
moved the view since this server saw it."
  (typep conn 'repl-backend-swank:swank-connection))

(defun call-in-inspector (conn id function)
  "FUNCTION (handle or NIL → result) under CONN's turn, on the view of handle
ID (built again when another handle moved the inspector), or on the current
view when ID is NIL (then the handle is the current owner). #111: on an
image-wide inspector (Swank) a replayable handle's view is always built again:
this server cannot see what other connections did."
  (repl:with-repl-turn (conn)
    (if id
        (let ((handle (find-inspector-handle id conn)))
          (unless (and (eq (inspector-owner conn) handle)
                       (not (and (image-wide-inspector-p conn) (inspector-handle-replayable handle))))
            (restore-inspector handle))
          (funcall function handle))
        (funcall function (inspector-owner conn)))))

(defun inspector-step (conn id kind &optional index)
  "Run KIND (:part INDEX, :action INDEX or :back) on handle ID's view (or the
current one). → the view (NIL: :back at the first view), and the id of the
handle it belongs to."
  (call-in-inspector
   conn id
   (lambda (handle)
     (let ((view (ecase kind
                   (:part (repl:repl-inspect-part conn index))
                   (:action (repl:repl-inspector-action conn index))
                   (:back (repl:repl-inspector-pop conn)))))
       (when handle
         (bt2:with-lock-held (*inspector-lock*)
           (ecase kind
             (:part (when (typep view 'repl:inspector-view)
                      (push index (inspector-handle-path handle))))
             (:back (when view (pop (inspector-handle-path handle))))
             (:action (setf (inspector-handle-replayable handle) nil)))))
       (values view (and handle (inspector-handle-id handle)))))))
