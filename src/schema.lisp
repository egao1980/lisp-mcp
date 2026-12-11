(in-package #:lisp-mcp)

;;; JSON Schema for tool inputs, and argument access.

(defun input-schema (&rest properties)
  "PROPERTIES: (name type description &key required enum default items). A NIL
description is left out: the server instructions explain the common arguments.
ITEMS is the schema of an array's elements."
  (let ((props (make-hash-table :test #'equal))
        (required-names '()))
    (dolist (p properties)
      (destructuring-bind (name type description &key required enum default items) p
        (setf (gethash name props)
              (mcp:json-object "type" type
                "description" (or description :omit)
                "enum" (if enum (coerce enum 'vector) :omit)
                "default" (if default default :omit)
                "items" (or items :omit)))
        (when required (push name required-names))))
    (mcp:json-object "type" "object"
      "properties" props
      "required" (if required-names (coerce (nreverse required-names) 'vector) :omit))))

(defun schema-without (schema names)
  "A copy of SCHEMA without the properties NAMES (SCHEMA is not changed)."
  (let ((props (alexandria:copy-hash-table (gethash "properties" schema)))
        (required (gethash "required" schema)))
    (dolist (n names) (remhash n props))
    (mcp:json-object "type" "object"
                     "properties" props
                     "required" (let ((left (remove-if (lambda (n) (member n names :test #'string=))
                                                       (coerce (or required #()) 'list))))
                                  (if left (coerce left 'vector) :omit)))))

(defun json-false-p (v)
  (or (null v) (member v '(:false :null :json-false))
      (and (stringp v) (member (string-trim " " v) '("false" "0" "no" "nil" "") :test #'string-equal))))

(defun arg-name-variants (name)
  "NAME, then the spellings models carry over from other tools: camelCase
(expected_hash → expectedHash) and kebab-case (expected-hash)."
  (let ((parts (uiop:split-string name :separator "_")))
    (remove-duplicates
     (list name
           (format nil "~A~{~:(~A~)~}" (first parts) (rest parts))
           (substitute #\- #\_ name))
     :test #'string= :from-end t)))

(defun arg (args name &optional default)
  "Argument NAME of ARGS, also found under its camelCase or kebab-case
spelling; absent or null gives DEFAULT."
  (let ((v (loop for n in (arg-name-variants name)
                 for v = (mcp:param args n :absent)
                 unless (eq v :absent) return v
                 finally (return :absent))))
    (if (or (eq v :absent) (member v '(:null))) default v)))

(defun arg-bool (args name &optional default)
  (let ((v (arg args name :absent)))
    (cond ((eq v :absent) default)
          ((json-false-p v) nil)
          (t t))))

(defun arg-int (args name &optional default)
  (let ((v (arg args name)))
    (cond ((null v) default)
          ((integerp v) v)
          ((and (realp v) (= v (round v))) (round v))
          ((stringp v) (or (parse-integer v :junk-allowed t)
                           (error 'bad-argument :message (format nil "~A must be an integer" name))))
          (t (error 'bad-argument :message (format nil "~A must be an integer" name))))))

(defun arg-string (args name &optional default)
  (let ((v (arg args name)))
    (cond ((null v) default)
          ((stringp v) v)
          (t (princ-to-string v)))))

(defun require-arg (args name)
  (or (arg-string args name)
      (error 'bad-argument :message (format nil "Missing required argument ~A" name))))

;;; Locators

(defun definition-locator (s string)
  "(:definition op name [specializers]) from S, \"op name [(specializers)]\"."
  (let* ((space (position #\Space s))
         (op (and space (subseq s 0 space)))
         (rest (and space (string-trim " " (subseq s space))))
         (paren (and rest (position #\( rest)))
         (name (and rest (string-trim " " (if paren (subseq rest 0 paren) rest)))))
    (unless (and op (plusp (length rest)))
      (error 'bad-argument
             :message (format nil "Bad locator ~S: use e.g. \"defun foo\", \"defun foo//let[2]\", \"path:0.2\", \"line:12\"" string)))
    ;; one name after the operator: "defun foo  path:5 L12" is two locators
    (when (and (find-if (lambda (c) (member c '(#\Space #\Tab))) name)
               (not (char= (char name 0) #\|)))
      (error 'bad-argument
             :message (format nil "Bad locator ~S: give one locator, e.g. \"~A ~A\"~@[ or \"~A\"~]"
                              string op (subseq name 0 (position #\Space name))
                              (find-if (lambda (w) (alexandria:starts-with-subseq "path:" w))
                                       (uiop:split-string name :separator " ")))))
    (if paren
        (list :definition op name (subseq rest paren))
        (list :definition op rest))))

(defun parse-locator (string)
  "Locator syntax (documented once, in the server instructions):
  defun foo | defmethod print-object (my-class t) | defclass bar  → by definition
  path:0.2.1   → structural path (top-level index, then child indices)
  line:12 | line:12:4   → innermost form at line (1-based) / column (0-based);
                          on a top-level comment, its comment block
  offset:120   → innermost form containing character offset
  hash:abcd…   → top-level form whose text hash matches
  comment:12 | comment:12-14  → the comment block starting on line 12 (to 14)
  defun foo//let[2] | //defun x | let/@body[1]~L40  → a selector (0.11.0,
                          lisp-source-protocol's PARSE-SELECTOR)
A locator in double quotes (as results print it: \"defun foo\"  path:3, line
12) is read without the quotes and the rest."
  (let* ((s (string-trim " " string))
         (colon (position #\: s)))
    (when (and (> (length s) 2) (char= (char s 0) #\"))
      (let ((close (or (search "\"  " s)
                       (and (char= (char s (1- (length s))) #\")
                            ;; \"x\" alone is a string step
                            (find-if (lambda (c) (member c '(#\Space #\/))) s)
                            (1- (length s))))))
        (when (and close (> close 1))
          (return-from parse-locator (parse-locator (subseq s 1 close))))))
    (flet ((ints (text sep example)
             ;; strict: digits only, so "path:7 L18" is refused, not read as path:7
             (mapcar (lambda (part)
                       (if (and (plusp (length part)) (every #'digit-char-p part))
                           (parse-integer part)
                           (error 'bad-argument
                                  :message (format nil "Bad locator ~S: write it as ~A, with nothing after it"
                                                   string example))))
                     (uiop:split-string text :separator sep)))
           (selector ()
             (handler-case (src:parse-selector s)
               (src:bad-selector (e)
                 (error 'bad-argument :message (format nil "~A~%" e))))))
      (cond ((and colon (string-equal (subseq s 0 colon) "path"))
             (cons :path (ints (subseq s (1+ colon)) "." "\"path:7\" or \"path:0.2.1\"")))
            ((and colon (string-equal (subseq s 0 colon) "line"))
             (destructuring-bind (line &optional (column 0) &rest more)
                 (ints (subseq s (1+ colon)) ":" "\"line:12\" or \"line:12:4\"")
               (when more
                 (error 'bad-argument :message (format nil "Bad locator ~S: write it as \"line:12\" or \"line:12:4\"" string)))
               (list :line line :column column)))
            ((and colon (string-equal (subseq s 0 colon) "offset"))
             (list :offset (first (ints (subseq s (1+ colon)) "," "\"offset:120\""))))
            ((and colon (string-equal (subseq s 0 colon) "hash"))
             (list :hash (subseq s (1+ colon))))
            ((and colon (string-equal (subseq s 0 colon) "comment"))
             (destructuring-bind (line &optional last &rest more)
                 (ints (subseq s (1+ colon)) "-" "\"comment:12\" or \"comment:12-14\"")
               (when more
                 (error 'bad-argument :message (format nil "Bad locator ~S: write it as \"comment:12\" or \"comment:12-14\"" string)))
               (list* :comment line (and last (list last)))))
            ((or (zerop (length s))
                 (find-if (lambda (c) (find c "[@~")) s)
                 (search "//" s)
                 (find (char s 0) "*(:\"/")
                 (not (find #\Space s)))
             (selector))
            ((find #\/ s)
             ;; defun foo/let, or an old name with a slash: defun a/b
             (let ((old (handler-case (definition-locator s string) (bad-argument () nil))))
               (if old (list :either old (selector)) (selector))))
            (t (definition-locator s string))))))

