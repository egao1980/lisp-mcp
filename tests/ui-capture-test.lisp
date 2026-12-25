(in-package #:lisp-mcp/tests)

;;; #151: ui-capture returns an image-protocol capture as MCP image content
;;; (PNG, base64) after its text line. define-tool bodies may return content
;;; blocks as a second value. Uses ui-tools-test's image helpers.

(defun call-content (tool &rest kvs)
  "Call TOOL → (values content-blocks error-p): the result's content, a list of
JSON objects."
  (let ((result (mcp:call-tool *server* tool (apply #'mcp:json-object kvs))))
    (values (coerce (gethash "content" result) 'list) (gethash "isError" result))))

(defun load-png-encoder ()
  "Load image-backend-lisp (image-protocol and a PNG encoder) into the image under test."
  (image-eval (or (repl-protocol:system-registry-form (system-closure '("image-backend-lisp")))
                  (error "image-backend-lisp is not installed where this image looks (lisp-mcp.asd lists it under :cl-repo :ci :with)")))
  (call "repl-load-system" "system" "image-backend-lisp"))

(defparameter *image-camera*
  "(progn
  (defclass cl-user::photo-cam (stack-ui-headless:headless-backend) ())
  (defmethod stack-ui:backend-capabilities ((b cl-user::photo-cam)) (list* :capture t (call-next-method)))
  (defmethod stack-ui:backend-capture ((b cl-user::photo-cam) handle)
    (declare (ignore handle))
    (stack-image:make-image :width 4 :height 4 :format :rgba
                            :pixels (make-array 64 :element-type '(unsigned-byte 8) :initial-element 200)))
  :photo-cam)"
  "A capturing backend whose capture is a 4x4 image-protocol image.")

(deftest ui-capture-returns-image-content
  ;; #151: an image capture comes back as an image block, PNG in base64, after the text line
  (with-ui-image ()
    (load-png-encoder)
    (image-eval *image-camera*)
    (host "photo" :counter ":backend (make-instance (quote cl-user::photo-cam))")
    (call "ui-list")
    (multiple-value-bind (blocks error-p) (call-content "ui-capture" "run" "photo" "path" (keys "main"))
      (ok (not error-p) (format nil "~S" (mapcar #'alexandria:hash-table-alist blocks)))
      (ok (= 2 (length blocks)) "a text block, then an image block")
      (let ((text (first blocks)) (image (second blocks)))
        (ok (equal "text" (gethash "type" text)))
        (ok (search "4x4" (gethash "text" text)) "the text line names the size")
        (ok (search "PNG" (gethash "text" text)) "and the format")
        (ok (and image (equal "image" (gethash "type" image))))
        (ok (and image (equal "image/png" (gethash "mimeType" image))))
        (ok (and image (stringp (gethash "data" image))
                 ;; base64 of the PNG signature
                 (eql 0 (search "iVBORw0KGgo" (gethash "data" image))))
            "data is the PNG, base64")))))

(deftest ui-capture-without-encoding-protocol
  ;; #187: an image with a PNG encoder but no STACK-ENCODING:ENCODE sends the PNG
  ;; as integers; the server encodes the base64 itself
  (with-ui-image ()
    (load-png-encoder)
    (ok (search ":HIDDEN" (image-eval "(progn (rename-package \"STACK-ENCODING\" \"STACK-ENCODING-HIDDEN-187\") :hidden)"))
        "the image under test reports no STACK-ENCODING")
    (image-eval *image-camera*)
    (host "photo" :counter ":backend (make-instance (quote cl-user::photo-cam))")
    (call "ui-list")
    (multiple-value-bind (blocks error-p) (call-content "ui-capture" "run" "photo" "path" (keys "main"))
      (ok (not error-p) (format nil "~S" (mapcar #'alexandria:hash-table-alist blocks)))
      (ok (= 2 (length blocks)) "a text block, then an image block")
      (let ((image (second blocks)))
        (ok (and image (equal "image" (gethash "type" image))))
        (ok (and image (equal "image/png" (gethash "mimeType" image))))
        (ok (and image (stringp (gethash "data" image))
                 (eql 0 (search "iVBORw0KGgo" (gethash "data" image))))
            "data is the PNG, base64, encoded by the server")))
    (image-eval "(progn (rename-package \"STACK-ENCODING-HIDDEN-187\" \"STACK-ENCODING\") :back)")))

(deftest ui-capture-without-a-png-encoder
  ;; #151: an image capture in an image with no PNG encoder: the text line says
  ;; so, no image block, no tool error
  (with-ui-image ()
    (load-png-encoder)
    (image-eval "(progn (mapc (function stack-image:unregister-image-backend) (stack-image:image-backends)) :gone)")
    (image-eval *image-camera*)
    (host "photo" :counter ":backend (make-instance (quote cl-user::photo-cam))")
    (call "ui-list")
    (multiple-value-bind (blocks error-p) (call-content "ui-capture" "run" "photo" "path" (keys "main"))
      (ok (not error-p))
      (ok (= 1 (length blocks)) "text only")
      (ok (search "PNG" (gethash "text" (first blocks))) (gethash "text" (first blocks))))))

(deftest define-tool-returns-content-blocks
  ;; #151: a define-tool body's second value, a list of content blocks, follows
  ;; its text; text-only tools are unchanged
  (let ((lisp-mcp::*tools* lisp-mcp::*tools*))
    (lisp-mcp::define-tool "test-blocks" (args :description "blocks" :group :source)
        '()
      (values "two blocks"
              (list (mcp:json-object "type" "image" "data" "QUJD" "mimeType" "image/png"))))
    (with-project (root)
      (multiple-value-bind (blocks error-p) (call-content "test-blocks")
        (ok (not error-p))
        (ok (equal '("text" "image") (mapcar (lambda (b) (gethash "type" b)) blocks)))
        (ok (equal "two blocks" (gethash "text" (first blocks))))
        (ok (equal "QUJD" (gethash "data" (second blocks)))))
      (multiple-value-bind (blocks) (call-content "source-outline" "path" "missing.lisp")
        (ok (= 1 (length blocks)) "a text tool still gives one block")))))
