;;; Companion of ../unused-local-nicknames-cross-file.lisp (not linted itself:
;;; the fixture harness lints only clean/*.lisp): code of the package defined
;;; there, using its local nickname A.

(in-package #:test-unused-nicknames-cross-file)

(defun listify (x)
  "Return X as a list."
  (a:ensure-list x))
