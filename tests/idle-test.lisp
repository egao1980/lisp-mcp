(in-package #:lisp-mcp/tests)

;;; #220: idle images go to disk and come back with the next call. Real SBCL
;;; images over HTTP; uses single-server-test's helpers.

(defun image-directory (root)
  (merge-pathnames ".images/" root))

(defun images-on-disk (root)
  (let ((directory (image-directory root)))
    (and (probe-file directory) (lisp-mcp::image-files directory))))

(defun wait-until (function seconds)
  "FUNCTION's first true value within SECONDS, or NIL."
  (loop repeat (* 10 seconds)
        do (let ((value (funcall function))) (when value (return value)))
           (sleep 0.1)))

(defun saved-p (call)
  "True once CALL's session lists img as on disk, within 30 s."
  (wait-until (lambda () (search "img: on disk" (funcall call "repl-list"))) 30))

(defun saving-supported-p ()
  (cond ((uiop:os-windows-p) (skip "images cannot be saved on Windows yet") nil)
        (t t)))

(defmacro with-idle-server ((port root caller &rest serve-args) &body body)
  "BODY with a server that saves an image after a second, and CALLER, a client's."
  (let ((client (gensym "CLIENT")))
    `(let ((lisp-mcp::*session-sweep-seconds* 0.2))
       (with-http-server (,port ,root :save-idle 1 :image-directory (image-directory ,root) ,@serve-args)
         (let* ((,client (http-client ,port))
                (,caller (client-caller ,client 120)))
           ,@body)))))

(deftest an-idle-image-goes-to-disk-and-comes-back
  (with-project (root)
    (when (saving-supported-p)
      (with-idle-server (port root call)
        (funcall call "repl-spawn" "name" "img")
        (let ((process (session-process "img")))
          (funcall call "repl-eval" "code" "(progn (defpackage :kept (:use :cl)) (defvar cl-user::*kept* (list 1 2 3)) (defun cl-user::twice (x) (* 2 x)))")
          (ok (saved-p call) "written to disk")
          (ok (not (process-protocol:process-alive-p process)) "its process has ended"))
        (ok (= 1 (length (images-on-disk root))) "repl-list does not start it")
        ;; the tools of an image on disk stay listed
        (let ((lisp-mcp::*space* (find-if #'lisp-mcp::space-key (lisp-mcp::all-spaces lisp-mcp:*state*))))
          (ok (member "debug-step" (lisp-mcp:visible-tool-names) :test #'string=)))
        (multiple-value-bind (text error) (funcall call "repl-eval" "code" "(list cl-user::*kept* (cl-user::twice 21) (package-name :kept))")
          (ok (not error))
          (ok (search "img was idle" text) text)
          (ok (search "((1 2 3) 42 \"KEPT\")" text)))
        (ok (not (search "was idle" (funcall call "repl-eval" "code" "1"))) "said once")
        (ok (null (images-on-disk root)) "its file is gone")
        (ok (saved-p call) "a second time")
        (ok (search "=> 42" (funcall call "repl-eval" "code" "(cl-user::twice 21)")))
        (funcall call "repl-disconnect")))))

(deftest calls-at-once-start-one-image
  (with-project (root)
    (when (saving-supported-p)
      (with-idle-server (port root call)
        (funcall call "repl-spawn" "name" "img")
        (funcall call "repl-eval" "code" "(progn (defvar cl-user::*n* 0) (defvar cl-user::*l* (sb-thread:make-mutex)))")
        (ok (saved-p call))
        (let ((space (find-if #'lisp-mcp::space-key (lisp-mcp::all-spaces lisp-mcp:*state*))) (state lisp-mcp:*state*))
          (let ((connections (mapcar #'bt2:join-thread
                                     (loop repeat 4 collect (bt2:make-thread
                                                             (lambda ()
                                                               (let ((lisp-mcp:*state* state) (lisp-mcp::*space* space))
                                                                 (lisp-mcp:find-connection "img"))))))))
            (ok (every (lambda (c) (and c (eq c (first connections)))) connections) "one connection for all")))
        (ok (search "=> 0" (funcall call "repl-eval" "code" "cl-user::*n*")))
        (funcall call "repl-disconnect")))))

(deftest what-keeps-an-image-in-memory
  (with-project (root)
    (when (saving-supported-p)
      (with-idle-server (port root call)
        (loop for (why code timeout) in '(("a running job" "(sleep 8)" 1)
                                          ("the debugger" "(error \"stopped\")" 30)
                                          ("a thread of its own" "(progn (sb-thread:make-thread (lambda () (sleep 60)) :name \"web server\") :started)" 30))
              do (let ((lisp-mcp::*save-retry-seconds* 0))
                   (funcall call "repl-spawn" "name" "img")
                   (let ((process (session-process "img")))
                     (funcall call "repl-eval" "code" code "timeout" timeout)
                     (sleep 4)
                     (ok (process-protocol:process-alive-p process) why)
                     (ok (null (images-on-disk root)) (format nil "~A: nothing written" why)))
                   (funcall call "repl-disconnect" "connection" "img")))))))

(deftest a-later-server-offers-saved-images
  (with-project (root)
    (when (saving-supported-p)
      (with-idle-server (port root call)
        (funcall call "repl-spawn" "name" "img")
        (funcall call "repl-eval" "code" "(defvar cl-user::*kept* :from-before)")
        (ok (saved-p call)))
      ;; a server of its own, as after a restart
      (let ((*server* (lisp-mcp:make-lisp-mcp-server :root root)))
        (with-idle-server (port root call)
          (let ((list (funcall call "repl-list")))
            (ok (search "img" list) list))
          (multiple-value-bind (text error) (funcall call "repl-connect" "adopt" "img")
            (ok (not error) text))
          (ok (search ":FROM-BEFORE" (funcall call "repl-eval" "code" "cl-user::*kept*")))
          (funcall call "repl-disconnect"))))))

(deftest saved-images-are-dropped
  (with-project (root)
    (when (saving-supported-p)
      (with-idle-server (port root call)
        (funcall call "repl-spawn" "name" "img")
        (ok (saved-p call))
        (let ((text (funcall call "repl-disconnect" "connection" "img")))
          (ok (search "saved image is deleted" text) text))
        (ok (null (images-on-disk root)) "a disconnect deletes the file"))
      ;; an ended session's: by age
      (let ((age lisp-mcp::*saved-image-seconds*))
        (with-idle-server (port root call :orphan-timeout 0)
          (funcall call "repl-spawn" "name" "img")
          (ok (saved-p call))
          (dolist (space (lisp-mcp::all-spaces lisp-mcp:*state*))
            (when (lisp-mcp::space-key space) (setf (lisp-mcp::space-ended space) t)))
          (sleep 2)
          (ok (images-on-disk root) "the orphan timeout leaves it")
          (unwind-protect
               (progn (setf lisp-mcp::*saved-image-seconds* 0)
                 (ok (wait-until (lambda () (null (images-on-disk root))) 10) "too old: gone"))
            (setf lisp-mcp::*saved-image-seconds* age)))))))

(deftest the-instructions-tell-of-idle-images
  (with-project (root)
    (let* ((*server* (lisp-mcp:make-lisp-mcp-server :root root :tools "image"))
           (handle (lisp-mcp:serve-http *server* :port (free-port) :token *test-token* :save-idle 3600 :orphan-timeout 14400
                                                 :image-directory (image-directory root))))
      (unwind-protect
           (let ((text (mcp:mcp-server-instructions *server*)))
             (ok (search "no call has used for 1 hour is written to disk" text))
             (ok (search "4 hours after the last call" text))
             (ok (search "one on disk is kept 7 days" text)))
        (http-server-protocol:stop handle)))))

(deftest a-record-that-makes-no-sense-is-left-alone
  (with-project (root)
    (let ((directory (lisp-mcp::prepare-image-directory (image-directory root))))
      (loop for (name . text) in '(("a" . "(((") ("b" . "#.(error \"evaluated\")") ("c" . "(:lisp-mcp-image 1 :name 3)")
                                   ("d" . "(:lisp-mcp-image 1 :name \"x\" :session \"s\" :endpoint \"/mcp\" :backend \"slynk\" :directory \"/\" :command (\"sbcl\") :time 1)"))
            do (write-project-file directory (format nil "~A.sexp" name) text))
      (ok (every #'null (mapcar #'lisp-mcp::read-image-record (lisp-mcp::image-files directory "sexp")))
          "unreadable, evaluated, badly typed, or without its image"))))
