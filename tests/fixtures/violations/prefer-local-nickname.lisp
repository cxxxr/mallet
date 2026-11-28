;;; Test cases for prefer-local-nickname rule
(defpackage #:my-app/main
  (:use #:cl)
  (:local-nicknames (#:string #:my-app/utils/string)))
(in-package #:my-app/main)

;;; Violations - qualified with a hierarchical package name
(defun bad-function (x)
  (my-app/utils/string:starts-with "a" x))

(defun another-bad (x)
  (mapcar #'my-app/db:find-row (my-app/db:rows x)))

;;; Valid - through the local nickname
(defun good-function (x)
  (string:starts-with "a" x))

;;; Valid - a short package name
(defun also-good (x)
  (alexandria:ensure-list x))
