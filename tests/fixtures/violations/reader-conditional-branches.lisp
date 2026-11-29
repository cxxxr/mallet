;;; Violations inside #-feature forms are reported (issue #12).

#-sbcl
(defun not-on-sbcl ()
  (ignore-errors (do-something)))

#-(or sbcl ccl)
(defun neither ()
  (ignore-errors (do-something)))

;;; Commented-out code is never read by any implementation: not reported.
#+(or)
(defun disabled ()
  (ignore-errors (do-something)))

#-(and)
(defun also-disabled ()
  (ignore-errors (do-something)))
