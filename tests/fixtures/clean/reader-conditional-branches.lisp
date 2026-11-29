;;; Code under #-feature is linted like code under #+feature (issue #12).
;;; Symbols used only in a #- branch count as used.

(defpackage #:reader-conditional-branches
  (:use #:cl)
  (:import-from #:alexandria
                #:ensure-list
                #:flatten))
(in-package #:reader-conditional-branches)

(defun baz (x)
  (flatten x))

#-clysm
(defun bar (x)
  (ensure-list x))

;;; Both branches are read, so this IF has an else branch whatever the
;;; implementation.
(defun pick (x)
  (if x
      #+sbcl :sbcl #-sbcl :other
      nil))
