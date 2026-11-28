(defpackage #:mallet/fixer
  (:use #:cl)
  (:local-nicknames
   (#:errors #:mallet/errors)
   (#:violation #:mallet/violation))
  (:export #:apply-fixes
           #:apply-fixes-to-file
           #:sort-violations-for-output))
(in-package #:mallet/fixer)

(defun apply-fixes (violations &key dry-run)
  "Apply fixes from VIOLATIONS to their respective files.

VIOLATIONS - List of violation objects (may include unfixable violations)
DRY-RUN - If T, don't write files, just return what would be fixed

Returns (values fixed-count fixed-violations unfixed-violations write-error-p)
  - fixed-count: Number of violations that were fixed
  - fixed-violations: List of violations that were fixed
  - unfixed-violations: List of violations that couldn't be fixed
  - write-error-p: T when any file write failed"
  (check-type violations list)

  ;; Group violations by file
  (let ((by-file (make-hash-table :test 'equal))
        (fixed-violations '())
        (unfixed-violations '())
        (write-error-p nil))

    ;; Group violations by file pathname
    (dolist (v violations)
      (let ((file (violation:violation-file v))
            (fix (violation:violation-fix v)))
        (if fix
            (push v (gethash file by-file))
            (push v unfixed-violations))))

    ;; Apply fixes file by file in deterministic pathname order.
    (dolist (file (sorted-hash-keys by-file))
      (let ((file-violations (gethash file by-file)))
        (handler-case
            (multiple-value-bind (fixed skipped)
                (apply-fixes-to-file file file-violations :dry-run dry-run)
              (setf fixed-violations (nconc fixed-violations fixed))
              (setf unfixed-violations (nconc skipped unfixed-violations)))
          (error (e)
            (setf write-error-p t)
            (report-write-error file e)
            (setf unfixed-violations
                  (nconc (write-error-violations file-violations e)
                         unfixed-violations))))))

    (values (length fixed-violations)
            (sort-violations-for-output fixed-violations)
            (sort-violations-for-output unfixed-violations)
            write-error-p)))

(defun apply-fixes-to-file (file violations &key dry-run)
  "Apply fixes from VIOLATIONS to FILE.

FILE - Pathname to fix
VIOLATIONS - List of violations for this file (all must have fix metadata)
DRY-RUN - If T, don't write file

Returns (values fixed-violations skipped-violations).  A violation is skipped
when its fix overlaps another fix applied in this run; it can be fixed by the
next run."
  (check-type file pathname)
  (check-type violations list)

  ;; Read file content
  (let ((text (uiop:read-file-string file)))

    ;; Every fix was computed against the original TEXT.  Accept fixes in
    ;; violation order (bottom to top), skipping a fix whose span overlaps the
    ;; span of a fix already accepted: applying it to the changed text could
    ;; undo or corrupt the other fix.  A skipped violation is left for the
    ;; next run.  Accepted fixes are applied from the end of the text to the
    ;; start, so each one still finds its text at its original position.
    (let ((sorted (sort (copy-list violations)
                        (lambda (a b)
                          (let ((line-a (violation:violation-line a))
                                (line-b (violation:violation-line b)))
                            (or (> line-a line-b)
                                (and (= line-a line-b)
                                     (> (violation:violation-column a)
                                        (violation:violation-column b))))))))
          (accepted-keys (make-hash-table :test 'equal))
          (accepted-fixes '())
          (fixed '())
          (skipped '()))
      (dolist (v sorted)
        (let* ((fix (violation:violation-fix v))
               (key (fix-key fix)))
          (cond
            ;; Same fix as one already accepted (e.g. shared by several violations)
            ((gethash key accepted-keys)
             (push v fixed))
            ((some (lambda (other) (fix-spans-overlap-p fix other)) accepted-fixes)
             (push v skipped))
            (t
             (setf (gethash key accepted-keys) t)
             (push fix accepted-fixes)
             (push v fixed)))))

      (dolist (fix (sort accepted-fixes #'span-position> :key #'fix-span-start))
        (setf text (apply-fix text fix)))

      ;; Write fixed content back to file atomically (unless dry-run)
      (unless dry-run
        (atomic-write-file file text))

      (values (nreverse fixed) (nreverse skipped)))))

(defun fix-span (fix)
  "Return the span of the original text that FIX changes, as
(values start-line start-column end-line end-column).  Line-based fixes
span whole lines; :append-to-file spans the end of the file."
  (let ((whole most-positive-fixnum))
    (ecase (violation:violation-fix-type fix)
      (:replace-line
       (let ((n (violation:violation-fix-line-number fix)))
         (values n 0 n whole)))
      ((:delete-lines :replace-form)
       (values (violation:violation-fix-start-line fix) 0
               (violation:violation-fix-end-line fix) whole))
      (:delete-range
       (values (violation:violation-fix-start-line fix)
               (violation:violation-fix-start-column fix)
               (violation:violation-fix-end-line fix)
               (violation:violation-fix-end-column fix)))
      (:append-to-file
       (values whole whole whole whole)))))

(defun fix-span-start (fix)
  "Return the start of FIX's span as (LINE . COLUMN)."
  (multiple-value-bind (line column) (fix-span fix)
    (cons line column)))

(defun span-position< (a b)
  "Return T if position A, a (LINE . COLUMN) cons, is before position B."
  (or (< (car a) (car b))
      (and (= (car a) (car b)) (< (cdr a) (cdr b)))))

(defun span-position> (a b)
  "Return T if position A is after position B."
  (span-position< b a))

(defun fix-spans-overlap-p (fix-a fix-b)
  "Return T if the spans of FIX-A and FIX-B overlap.  Spans that only touch
\(one ends where the other starts) do not overlap."
  (if (or (eq (violation:violation-fix-type fix-a) :append-to-file)
          (eq (violation:violation-fix-type fix-b) :append-to-file))
      nil
      (multiple-value-bind (a-start-line a-start-col a-end-line a-end-col) (fix-span fix-a)
        (multiple-value-bind (b-start-line b-start-col b-end-line b-end-col) (fix-span fix-b)
          (and (span-position< (cons a-start-line a-start-col) (cons b-end-line b-end-col))
               (span-position< (cons b-start-line b-start-col) (cons a-end-line a-end-col)))))))

(defun sorted-hash-keys (hash-table)
  "Return HASH-TABLE keys sorted by pathname namestring."
  (sort (loop for key being the hash-keys of hash-table collect key)
        #'string<
        :key #'namestring))

(defun sort-violations-for-output (violations)
  "Return VIOLATIONS sorted by pathname, line, and column."
  (sort (copy-list violations)
        (lambda (left right)
          (let ((left-file (namestring (violation:violation-file left)))
                (right-file (namestring (violation:violation-file right))))
            (cond
              ((string< left-file right-file) t)
              ((string< right-file left-file) nil)
              ((< (violation:violation-line left)
                  (violation:violation-line right)) t)
              ((< (violation:violation-line right)
                  (violation:violation-line left)) nil)
              (t
               (< (violation:violation-column left)
                  (violation:violation-column right))))))))

(defun write-error-violations (violations condition)
  "Return warning violations that represent failed writes for VIOLATIONS."
  (let ((message (format nil "Could not write fixed file: ~A"
                         (condition-message condition))))
    (loop for v in violations
          when (violation:violation-fix v)
          collect (make-instance 'violation:violation
                                 :rule (violation:violation-rule v)
                                 :file (violation:violation-file v)
                                 :line (violation:violation-line v)
                                 :column (violation:violation-column v)
                                 :severity :warning
                                 :message message
                                 :category (violation:violation-category v)))))

(defun report-write-error (file condition)
  "Report a per-file write failure without exposing implementation objects."
  (format *error-output* "Error: Could not write ~A: ~A.~%"
          (namestring file)
          (condition-message condition)))

(defun condition-message (condition)
  "Return CONDITION as a user-facing diagnostic string."
  (let ((message (princ-to-string condition)))
    (when (typep condition 'file-error)
      (let ((path (file-error-pathname condition)))
        (when path
          (setf message
                (replace-substring message
                                   (write-to-string path :escape t)
                                   (namestring path))))))
    message))

(defun replace-substring (string old new)
  "Return STRING with every occurrence of OLD replaced by NEW."
  (check-type string string)
  (check-type old string)
  (check-type new string)
  (with-output-to-string (out)
    (loop with old-length = (length old)
          for start = 0 then (+ position old-length)
          for position = (and (< start (length string))
                              (search old string :start2 start))
          do (cond
               (position
                (write-string string out :start start :end position)
                (write-string new out))
               (t
                (write-string string out :start start)
                (return))))))

(defun atomic-write-file (file content)
  "Write CONTENT to FILE by creating a temp file beside it then renaming."
  (check-type file pathname)
  (check-type content string)
  (let ((temp-file (make-temp-pathname file))
        (mode (file-permission-mode file)))
    (unwind-protect
         (progn
           (ensure-file-writable file)
           (with-open-file (out temp-file
                                :direction :output
                                :if-exists :error
                                :if-does-not-exist :create)
             (write-string content out)
             (finish-output out))
           (when mode #+sbcl (sb-posix:chmod temp-file mode) #-sbcl nil)
           (uiop:rename-file-overwriting-target temp-file file))
      (when (probe-file temp-file)
        (delete-file-if-present temp-file)))))

(defun file-permission-mode (file)
  "Return FILE's permission bits, or NIL when FILE does not exist or the platform cannot report permission bits."
  (when (probe-file file)
    #+sbcl (logand (sb-posix:stat-mode (sb-posix:stat file)) #o7777)
    #-sbcl nil))

(defun delete-file-if-present (file)
  "Delete FILE when possible, ignoring only file-system cleanup failures."
  (handler-case
      (delete-file file)
    (file-error () nil)))

(defun ensure-file-writable (file)
  "Signal a file error if FILE exists but cannot be opened for writing."
  (when (probe-file file)
    (with-open-file (stream file
                            :direction :output
                            :if-exists :append
                            :if-does-not-exist nil)
      stream)))

(defun make-temp-pathname (file)
  "Return a unique temporary pathname in FILE's directory."
  (let ((directory (uiop:pathname-directory-pathname file)))
    (loop for name = (format nil ".~A.mallet-tmp-~D-~D"
                             (file-namestring file)
                             (get-universal-time)
                             (random most-positive-fixnum))
          for temp = (merge-pathnames name directory)
          unless (probe-file temp)
          return temp)))

(defun fix-key (fix)
  "Generate a unique key for a fix for deduplication purposes.
Two fixes with the same key are considered identical and only one should be applied."
  (list (violation:violation-fix-type fix)
        (violation:violation-fix-line-number fix)
        (violation:violation-fix-replacement-content fix)
        (violation:violation-fix-start-line fix)
        (violation:violation-fix-end-line fix)
        (violation:violation-fix-start-column fix)
        (violation:violation-fix-end-column fix)
        (violation:violation-fix-appended-content fix)))

(defun apply-fix (text fix)
  "Apply a single FIX to TEXT, returning modified TEXT.

TEXT - The file content as a string
FIX - A violation-fix struct

Returns the modified text."
  (check-type text string)
  (check-type fix violation:violation-fix)

  (ecase (violation:violation-fix-type fix)
    (:replace-line
     (apply-replace-line text
                         (violation:violation-fix-line-number fix)
                         (violation:violation-fix-replacement-content fix)))

    (:append-to-file
     (apply-append-to-file text
                           (violation:violation-fix-appended-content fix)))

    (:delete-lines
     (apply-delete-lines text
                         (violation:violation-fix-start-line fix)
                         (violation:violation-fix-end-line fix)))

    (:delete-range
     (apply-delete-range text
                         (violation:violation-fix-start-line fix)
                         (violation:violation-fix-start-column fix)
                         (violation:violation-fix-end-line fix)
                         (violation:violation-fix-end-column fix)))

    (:replace-form
     (apply-replace-form text
                         (violation:violation-fix-start-line fix)
                         (violation:violation-fix-end-line fix)
                         (violation:violation-fix-replacement-content fix)))))

(defun apply-replace-line (text line-number new-content)
  "Replace line LINE-NUMBER in TEXT with NEW-CONTENT.

LINE-NUMBER - 1-indexed line number
NEW-CONTENT - Replacement content (without trailing newline)

Returns modified text."
  (check-type text string)
  (check-type line-number (integer 1))
  (check-type new-content string)

  (with-output-to-string (out)
    (with-input-from-string (in text)
      (loop for current-line from 1
            for line = (read-line in nil nil)
            while line
            do (if (= current-line line-number)
                   (write-line new-content out)
                   (write-line line out))))))

(defun apply-append-to-file (text content)
  "Append CONTENT to end of TEXT.

CONTENT - Content to append

Returns modified text."
  (check-type text string)
  (check-type content string)

  (concatenate 'string text content))

(defun apply-delete-lines (text start-line end-line)
  "Delete lines START-LINE through END-LINE (inclusive) from TEXT.

START-LINE - 1-indexed starting line
END-LINE - 1-indexed ending line

Returns modified text."
  (check-type text string)
  (check-type start-line (integer 1))
  (check-type end-line (integer 1))

  (when (< end-line start-line)
    (error 'errors:mallet-simple-error :format-control "end-line (~A) must be >= start-line (~A)"
           :format-arguments (list end-line start-line)))

  (with-output-to-string (out)
    (with-input-from-string (in text)
      (loop for current-line from 1
            for line = (read-line in nil nil)
            while line
            do (unless (and (<= start-line current-line)
                            (<= current-line end-line))
                 (write-line line out))))))

(defun apply-delete-range (text start-line start-column end-line end-column)
  "Delete a precise character range from TEXT.

START-LINE - 1-indexed starting line
START-COLUMN - 0-indexed starting column
END-LINE - 1-indexed ending line
END-COLUMN - 0-indexed ending column (exclusive)

Returns modified text with the range deleted."
  (check-type text string)
  (check-type start-line (integer 1))
  (check-type start-column (integer 0))
  (check-type end-line (integer 1))
  (check-type end-column (integer 0))

  (with-output-to-string (out)
    (with-input-from-string (in text)
      (loop for current-line from 1
            for line = (read-line in nil nil)
            while line
            do (cond
                 ;; Before the range: write line as-is
                 ((< current-line start-line)
                  (write-line line out))

                 ;; Single line deletion
                 ((= start-line end-line current-line)
                  (let ((before (subseq line 0 start-column))
                        (after (if (< end-column (length line))
                                   (subseq line end-column)
                                   "")))
                    (write-line (concatenate 'string before after) out)))

                 ;; Start line of multi-line deletion
                 ((= current-line start-line)
                  (write-string (subseq line 0 start-column) out))

                 ;; End line of multi-line deletion
                 ((= current-line end-line)
                  (let ((after (if (< end-column (length line))
                                   (subseq line end-column)
                                   "")))
                    (write-line after out)))

                 ;; Middle lines of multi-line deletion: skip
                 ((and (> current-line start-line)
                       (< current-line end-line))
                  nil)

                 ;; After the range: write line as-is
                 ((> current-line end-line)
                  (write-line line out)))))))

(defun apply-replace-form (text start-line end-line replacement-content)
  "Replace lines START-LINE through END-LINE in TEXT with REPLACEMENT-CONTENT.

START-LINE - 1-indexed starting line
END-LINE - 1-indexed ending line
REPLACEMENT-CONTENT - New content to insert

Returns modified text.

Note: REPLACEMENT-CONTENT should include its own trailing newline.
If it doesn't end with a newline, one will be added automatically to prevent
the next line from being concatenated."
  (check-type text string)
  (check-type start-line (integer 1))
  (check-type end-line (integer 1))
  (check-type replacement-content string)

  (when (< end-line start-line)
    (error 'errors:mallet-simple-error :format-control "end-line (~A) must be >= start-line (~A)"
           :format-arguments (list end-line start-line)))

  (with-output-to-string (out)
    (with-input-from-string (in text)
      (loop for current-line from 1
            for line = (read-line in nil nil)
            while line
            do (cond
                 ;; Before the form: write line as-is
                 ((< current-line start-line)
                  (write-line line out))
                 ;; At start of form: write replacement
                 ((= current-line start-line)
                  ;; Ensure replacement ends with newline to avoid concatenation
                  (if (and (> (length replacement-content) 0)
                           (char= (char replacement-content (1- (length replacement-content))) #\Newline))
                      (write-string replacement-content out)
                      (write-line replacement-content out)))
                 ;; Inside or at end of form: skip
                 ((<= current-line end-line)
                  nil)
                 ;; After the form: write line as-is
                 (t
                  (write-line line out)))))))
