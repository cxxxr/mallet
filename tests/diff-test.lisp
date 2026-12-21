(defpackage #:mallet/tests/diff
  (:use #:cl #:rove)
  (:local-nicknames
   (#:diff #:mallet/diff)
   (#:violation #:mallet/violation)))
(in-package #:mallet/tests/diff)

(defun lines (&rest strings)
  (format nil "~{~A~%~}" strings))

(defun make-violation (line &optional end-line)
  (make-instance 'violation:violation
                 :rule :test
                 :file #p"x.lisp"
                 :line line
                 :column 0
                 :end-line end-line
                 :severity :warning
                 :message "test"))

(deftest parse-unified-diff-added-lines
  (testing "each hunk gives the lines it added on the new side"
    (ok (equal '(("src/a.lisp" (3 . 4) (10 . 10)))
               (diff:parse-unified-diff
                (lines "diff --git a/src/a.lisp b/src/a.lisp"
                       "index 1111111..2222222 100644"
                       "--- a/src/a.lisp"
                       "+++ b/src/a.lisp"
                       "@@ -2,0 +3,2 @@"
                       "+one"
                       "+two"
                       "@@ -9 +10 @@"
                       "-old"
                       "+new")))))
  (testing "a hunk that only deletes lines adds nothing"
    (ok (equal '(("a.lisp"))
               (diff:parse-unified-diff
                (lines "diff --git a/a.lisp b/a.lisp"
                       "--- a/a.lisp"
                       "+++ b/a.lisp"
                       "@@ -5,2 +4,0 @@"
                       "-gone"
                       "-gone")))))
  (testing "a deleted file is left out"
    (ok (null (diff:parse-unified-diff
               (lines "diff --git a/a.lisp b/a.lisp"
                      "deleted file mode 100644"
                      "--- a/a.lisp"
                      "+++ /dev/null"
                      "@@ -1 +0,0 @@"
                      "-gone")))))
  (testing "an added line that looks like a file header stays in its hunk"
    (ok (equal '(("a.lisp" (1 . 2)))
               (diff:parse-unified-diff
                (lines "diff --git a/a.lisp b/a.lisp"
                       "--- a/a.lisp"
                       "+++ b/a.lisp"
                       "@@ -0,0 +1,2 @@"
                       "+++ b/other.lisp"
                       "+x"))))))

(deftest violation-changed-p
  (testing "a one-line violation must sit on an added line"
    (ok (diff:violation-changed-p (make-violation 5) '((3 . 6))))
    (ok (not (diff:violation-changed-p (make-violation 7) '((3 . 6))))))
  (testing "a violation spanning lines counts when any of them was added"
    (ok (diff:violation-changed-p (make-violation 1 4) '((4 . 4))))
    (ok (not (diff:violation-changed-p (make-violation 1 3) '((4 . 4))))))
  (testing "an untouched file keeps nothing and a new file keeps everything"
    (ok (not (diff:violation-changed-p (make-violation 1) nil)))
    (ok (diff:violation-changed-p (make-violation 99) :all))))
