;;; Companion of ../unused-imported-symbols-cross-file.lisp (not linted itself:
;;; the fixture harness lints only clean/*.lisp): code of the package defined
;;; there, using one of its imported symbols.

(in-package #:test-unused-imports-cross-file)

(defun listify (x)
  "Return X as a list."
  (ensure-list x))
