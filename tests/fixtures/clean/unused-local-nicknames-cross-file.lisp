;;; Clean fixture for unused-local-nicknames: the package is defined here and
;;; its code continues in unused-local-nicknames-cross-file/use.lisp, which
;;; enters it with in-package and uses the nickname A.

(defpackage #:test-unused-nicknames-cross-file
  (:use #:cl)
  (:local-nicknames (#:a #:alexandria))
  (:export #:identity-of))
(in-package #:test-unused-nicknames-cross-file)

(defun identity-of (x)
  "Return X."
  x)
