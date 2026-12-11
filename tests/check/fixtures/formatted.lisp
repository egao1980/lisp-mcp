;;; lisp-check fixture: clean and formatted (tests/check-test.lisp).

(defpackage #:check-fixture-formatted
  (:use #:cl))

(in-package #:check-fixture-formatted)

(defmacro with-twice ((var value) &body body)
  `(let ((,var (* 2 ,value)))
     ,@body))

(defun total (items &key (key #'identity))
  (let ((sum 0))
    (dolist (item items sum)
      (incf sum (funcall key item)))))

(defun describe-total (items)
  (with-twice (doubled (total items))
    (if (> doubled 10)
        (format nil "big: ~D" doubled)
        (format nil "small: ~D" doubled))))

(defun pairs (list)
  (loop for (a b) on list by #'cddr
        collect (cons a b)))

(defparameter *table*
  (list (list :a 1
              :b 2)
        (list :c 3)))
