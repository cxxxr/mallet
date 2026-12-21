(defpackage #:mallet/diff
  (:use #:cl)
  (:local-nicknames
   (#:errors #:mallet/errors)
   (#:violation #:mallet/violation))
  (:export #:parse-unified-diff
           #:changed-lines
           #:violation-changed-p))
(in-package #:mallet/diff)

;;; Changed lines against a git base, for --diff-base.
;;;
;;; A project adopting a rule late has violations all over its existing code.
;;; Linting only the files a change touches still reports the old violations in
;;; them, so --diff-base keeps a violation only when its lines overlap the lines
;;; the change added.

(defun parse-hunk-header (line)
  "Return the start line and line count of the new side of the hunk header LINE,
or NIL when LINE is not a hunk header."
  (multiple-value-bind (match groups)
      (ppcre:scan-to-strings "^@@ -[0-9]+(?:,[0-9]+)? \\+([0-9]+)(?:,([0-9]+))? @@" line)
    (when match
      (values (parse-integer (aref groups 0))
              (if (aref groups 1) (parse-integer (aref groups 1)) 1)))))

(defun parse-unified-diff (text)
  "Parse TEXT, the output of git diff -U0, into an alist of (path . ranges).
PATH is relative to the repository root and each range is (start . end), the
lines the change added on the new side.  A file whose hunks only delete lines
maps to NIL; a deleted file is left out."
  (let ((files '())
        (current nil)
        (in-header nil))
    (with-input-from-string (in text)
      (loop for line = (read-line in nil)
            while line
            do (cond
                 ((uiop:string-prefix-p "diff --git " line)
                  (setf in-header t
                        current nil))
                 ;; Only the header names the file: an added line whose text starts
                 ;; with "++ b/" also begins with "+++ b/" in the hunk.
                 ((and in-header (uiop:string-prefix-p "+++ " line))
                  (setf current (when (uiop:string-prefix-p "+++ b/" line)
                                  (let ((entry (list (subseq line 6))))
                                    (push entry files)
                                    entry))))
                 ((uiop:string-prefix-p "@@ " line)
                  (setf in-header nil)
                  (when current
                    (multiple-value-bind (start count) (parse-hunk-header line)
                      (when (and start (plusp count))
                        (push (cons start (+ start count -1)) (cdr current)))))))))
    (mapcar (lambda (entry) (cons (car entry) (reverse (cdr entry))))
            (nreverse files))))

(defun run-git (directory base &rest args)
  "Run git with ARGS in DIRECTORY and return its standard output."
  (multiple-value-bind (output error-output status)
      (handler-case
          (uiop:run-program (list* "git" "-C" (uiop:native-namestring directory) args)
                            :output :string
                            :error-output :string
                            :ignore-error-status t)
        (error (e)
          (error 'errors:diff-base-failed :base base :reason (princ-to-string e))))
    (unless (zerop status)
      (error 'errors:diff-base-failed
             :base base
             :reason (string-trim '(#\Space #\Newline #\Return) error-output)))
    output))

(defun file-key (pathname)
  (let ((truename (probe-file pathname)))
    (and truename (uiop:native-namestring truename))))

(defun repository-changes (toplevel base)
  "Return a hash table from the native namestring of each changed file under
TOPLEVEL to its added line ranges, or :ALL for an untracked file."
  (let ((table (make-hash-table :test 'equal)))
    ;; --merge-base: a branch is compared with the point it left BASE, so commits
    ;; that reached BASE after that do not count as this change.
    (loop for (path . ranges)
            in (parse-unified-diff
                (run-git toplevel base "-c" "core.quotePath=false" "diff" "-U0"
                         "--no-color" "--no-ext-diff" "--merge-base" base "--"))
          for key = (file-key (merge-pathnames path toplevel))
          when key
            do (setf (gethash key table) ranges))
    ;; git diff does not show a new file that is not yet added, so all of it is new.
    (dolist (path (uiop:split-string
                   (run-git toplevel base "-c" "core.quotePath=false" "ls-files"
                            "--others" "--exclude-standard")
                   :separator '(#\Newline)))
      (let ((key (and (plusp (length path))
                      (file-key (merge-pathnames path toplevel)))))
        (when key
          (setf (gethash key table) :all))))
    table))

(defun changed-lines (files base)
  "Return a function that takes a file of FILES and returns its added line
ranges against the git ref BASE: a list of (start . end), :ALL when the whole
file is new, or NIL when the change does not touch it."
  (let ((tables (make-hash-table :test 'equal)))
    (flet ((table-for (file)
             (let ((toplevel (uiop:ensure-directory-pathname
                              (string-right-trim
                               '(#\Newline #\Return)
                               (run-git (uiop:pathname-directory-pathname file) base
                                        "rev-parse" "--show-toplevel")))))
               (or (gethash (uiop:native-namestring toplevel) tables)
                   (setf (gethash (uiop:native-namestring toplevel) tables)
                         (repository-changes toplevel base))))))
      ;; Read every repository up front so a bad ref fails before any output.
      (dolist (file files)
        (table-for file))
      (lambda (file)
        (let ((key (file-key file)))
          (and key (values (gethash key (table-for file)))))))))

(defun violation-changed-p (violation ranges)
  "Return true when the lines of VIOLATION overlap RANGES, as returned for its
file by the function from CHANGED-LINES."
  (or (eq ranges :all)
      (let* ((start (violation:violation-line violation))
             (end (max start (or (violation:violation-end-line violation) start))))
        (some (lambda (range)
                (and (<= (car range) end) (<= start (cdr range))))
              ranges))))
