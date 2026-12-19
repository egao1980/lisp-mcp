(in-package #:lisp-mcp/tests)

;;; lisp-mcp#135: files in another readtable's syntax are indexed and edited.
;;; Regions the standard readtable cannot read are opaque forms
;;; (lisp-source-protocol 0.5.0): kept byte for byte, never a refusal.

(defparameter *wat-file*
  "(in-package #:demo)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (setf *readtable* (wasm-protocol:wat-readtable)))

(defparameter *form*
  '#w(func $Add (result i32) ;; kept )
       (i32.const 42)))

(defun add-module ()
  (wat #w(module (func $Add (export \"add\") (result i32) (i32.const 0x2a)))))

(defun greet (name)
  #?\"Hello ${name}\")
")

(defparameter *interpol-file*
  "(in-package #:demo)

(named-readtables:in-readtable :interpol-syntax)

(defun pairs ()
  (list [1, 2] {:a 1, :b 2}))
")

(defparameter *wat-regions*
  '("#w(func $Add (result i32) ;; kept )
       (i32.const 42))"
    "#w(module (func $Add (export \"add\") (result i32) (i32.const 0x2a)))"
    "#?\"Hello ${name}\""))

(defun count-matches (needle text)
  (loop for start = 0 then (1+ p)
        for p = (search needle text :start2 start)
        while p count p))

(defun file-text (root name)
  (uiop:read-file-string (merge-pathnames name root)))

(defun keeps-regions (root name regions)
  (let ((text (file-text root name)))
    (every (lambda (r) (search r text)) regions)))

(deftest readtable-files-are-indexed
  (with-project (root)
    (write-project-file root "src/wat.lisp" *wat-file*)
    (write-project-file root "src/interpol.lisp" *interpol-file*)
    (let ((outline (call "source-outline" "path" "src/wat.lisp")))
      (ok (search "defparameter *form*  [path:2]" outline))
      (ok (search "defun add-module ()" outline))
      (ok (not (search "reader problems" outline))))
    (ok (search "(defun pairs ()" (call "source-read" "path" "src/interpol.lisp" "locator" "defun pairs")))
    (ok (search "#w(module" (call "source-read" "path" "src/wat.lisp" "locator" "(wat (:target _))")))
    (let ((check (call "source-check" "path" "src/wat.lisp" "rules" "none")))
      (ok (search "note opaque-syntax" check))
      (ok (search "read opaquely" check))
      (ok (not (search " error " check))))
    (let ((check (call "source-check" "path" "src/interpol.lisp" "rules" "none")))
      (ok (= 2 (count-matches "note opaque-syntax" check)) "[1, 2] and {:a 1, :b 2}"))
    (ok (search "defun ADD-MODULE" (call "source-find-definitions" "symbol" "add-module" "package" "demo")))
    (ok (not (nth-value 1 (call "source-find-references" "symbol" "demo:greet"))))))

(deftest readtable-files-are-edited
  (with-project (root)
    (write-project-file root "src/wat.lisp" *wat-file*)
    (write-project-file root "src/interpol.lisp" *interpol-file*)
    (multiple-value-bind (text error)
        (edits "src/wat.lisp"
               '("op" "replace" "locator" "(in-package _)" "code" "(in-package #:other)")
               '("op" "insert" "locator" "(defparameter *form* _)" "where" "after" "code" "(defvar *n* 1)")
               '("op" "wrap" "locator" "(wat _)" "head" "progn")
               '("op" "move" "locator" "(defparameter *form* _)" "target_locator" "defun greet" "where" "after")
               '("op" "rename-symbol" "symbol" "other:greet" "new_name" "hello"))
      (ok (not error) text))
    (ok (keeps-regions root "src/wat.lisp" *wat-regions*) "regions byte for byte")
    (let ((text (file-text root "src/wat.lisp")))
      (ok (search "(defun hello (name)" text))
      (ok (search "(progn (wat #w(module" text)))
    (multiple-value-bind (text error)
        (edit "op" "replace" "path" "src/wat.lisp" "locator" "(wat (:target _))"
              "code" "#w(module (func $b))")
      (ok (not error) text))
    (ok (search "(wat #w(module (func $b)))" (file-text root "src/wat.lisp")))
    (multiple-value-bind (text error)
        (edit "op" "insert" "path" "src/interpol.lisp" "locator" "defun pairs" "where" "after"
              "code" "(defun more () [3, 4])")
      (ok (not error) text))
    (ok (search "(defun more () [3, 4])" (file-text root "src/interpol.lisp")))
    (ok (not (nth-value 1 (edit "op" "delete" "path" "src/interpol.lisp" "locator" "defun pairs"))))
    (ok (not (nth-value 1 (edit "op" "new-file" "path" "src/new.lisp"
                                "code" (format nil "(in-package #:demo)~%~%(defparameter *m* '#w(module))")))))
    (ok (search "#w(module)" (file-text root "src/new.lisp")))))

(deftest misread-regions-are-never-written
  (with-project (root)
    (write-project-file root "src/wat.lisp" *wat-file*)
    (let ((before (file-text root "src/wat.lisp")))
      (multiple-value-bind (text error)
          (edit "op" "replace" "path" "src/wat.lisp" "locator" "(wat (:target _))"
                "code" "#w(module (; ) ;)")
        (ok error "a region with no end is refused")
        (ok (search "opaque" text) text))
      (ok (string= before (file-text root "src/wat.lisp")) "file unchanged"))))

(deftest opaque-regions-scan-as-read-eval
  (ok (member "lisp:read-eval" (lisp-mcp:form-resources "(list #w(module))") :test #'string=))
  (ok (member "lisp:read-eval" (lisp-mcp:form-resources "(f #?\"x ${y}\")") :test #'string=)))
