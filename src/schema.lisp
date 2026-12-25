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
  "NAME's boolean value in ARGS: NIL for JSON false, T for any other value, else
DEFAULT when absent."
  (let ((v (arg args name :absent)))
    (cond ((eq v :absent) default)
          ((json-false-p v) nil)
          (t t))))

(defun arg-int (args name &optional default)
  "NAME's integer value in ARGS: an integer, an integral number or a string
that is one integer (#156: \"12abc\" is refused), else DEFAULT when absent."
  (let ((v (arg args name)))
    (cond ((null v) default)
          ((integerp v) v)
          ((and (realp v) (= v (round v))) (round v))
          ((and (stringp v)
                (multiple-value-bind (n end) (parse-integer v :junk-allowed t)
                  (and n (= end (length (string-right-trim " " v))) n))))
          (t (bad-argument "~A must be an integer" name)))))

(defun arg-string (args name &optional default)
  "NAME's value in ARGS as a string (a non-string is printed with PRINC), else
DEFAULT when absent or null."
  (let ((v (arg args name)))
    (cond ((null v) default)
          ((stringp v) v)
          (t (princ-to-string v)))))

(defun require-arg (args name)
  (or (arg-string args name)
      (bad-argument "Missing required argument ~A" name)))

;;; Locators

(defun parse-locator (string)
  "STRING as a locator (lisp-source-protocol's STRING-LOCATOR):
  (defun foo _ ___ (:target (let ___)))  → a pattern, the main form
  defun foo | defmethod m (c t)          → a definition
  defun foo//let | //defun x | f/@body   → a string selector
  path:0.2.1 | line:12[:col] | offset:N | hash:H | comment:N[-M]
A result line pasted whole is read up to its path: (setf a x)  path:3.1
and \"defun foo\"  path:3 give the pattern or the quoted locator."
  (let ((s (string-trim " " string)))
    (let ((cut (and (plusp (length s)) (char= (char s 0) #\()
                    (or (search "  path:" s) (search "  comment:" s)))))
      (when cut (setf s (string-trim " " (subseq s 0 cut)))))
    (when (and (> (length s) 2) (char= (char s 0) #\"))
      (let ((close (or (search "\"  " s)
                       (and (char= (char s (1- (length s))) #\")
                            ;; \"x\" alone is a string step
                            (find-if (lambda (c) (member c '(#\Space #\/))) s)
                            (1- (length s))))))
        (when (and close (> close 1))
          (return-from parse-locator (parse-locator (subseq s 1 close))))))
    (handler-case (src:string-locator s)
      (src:bad-selector (e)
        (bad-argument "~A~%" e)))))

