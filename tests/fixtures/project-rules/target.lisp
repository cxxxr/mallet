(defpackage #:project-rules-target
  (:use #:cl))
(in-package #:project-rules-target)

(defun use-legacy ()
  (legacy:find-account 1))

(defun use-legacy-internal ()
  (mapcar #'legacy::helper '(1 2)))

(defun not-legacy ()
  ;; legacy:in-comment is not code
  (list "legacy:in-string" (my-legacy:other)))

; mallet:suppress no-legacy-prefix
(defun suppressed ()
  (legacy:find-account 2))
