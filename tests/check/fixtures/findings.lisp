;;; lisp-check fixture: three known lint findings (tests/check-test.lisp).

(defpackage #:check-fixture
  (:use #:cl)
  (:export #:documented #:undocumented #:nowhere))

(in-package #:check-fixture)

(defun documented (x)
  "Twice X."
  (* 2 x))

(defun undocumented (x y)
  (* 2 x))
