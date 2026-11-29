;;; Clean fixture for unused-imported-symbols: the package is defined here and
;;; its code continues in unused-imported-symbols-cross-file/use.lisp, which
;;; enters it with in-package and uses ENSURE-LIST (issue #13).

(defpackage #:test-unused-imports-cross-file
  (:use #:cl)
  (:import-from #:alexandria
                #:ensure-list
                #:flatten)
  (:export #:flatten-all))
(in-package #:test-unused-imports-cross-file)

(defun flatten-all (x)
  "Flatten X."
  (flatten x))
