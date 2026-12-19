(defpackage #:mallet/rules/forms/package
  (:use #:cl)
  (:local-nicknames
   (#:base #:mallet/rules/base)
   (#:violation #:mallet/violation)
   (#:parser #:mallet/parser)
   (#:suppression #:mallet/suppression)
   (#:pkg-exports #:mallet/rules/forms/package-exports))
  (:export #:interned-package-symbol-rule
           #:unused-local-nicknames-rule
           #:unused-imported-symbols-rule
           #:no-package-use-rule
           #:one-package-per-file-rule))
(in-package #:mallet/rules/forms/package)

(defun defpackage-form-p (expr)
  "Check if EXPR is a defpackage or uiop:define-package form."
  (and (consp expr)
       (stringp (first expr))
       (or (base:symbol-matches-p (first expr) "DEFPACKAGE")
           (base:symbol-matches-p (first expr) "DEFINE-PACKAGE"))))

(defun in-package-form-p (expr)
  "Check if EXPR is an in-package form."
  (and (consp expr)
       (stringp (first expr))
       (base:symbol-matches-p (first expr) "IN-PACKAGE")))

;;; Interned Package Symbol Rule

(defclass interned-package-symbol-rule (base:rule)
  ()
  (:default-initargs
   :name :defpackage-interned-symbol
   :description "Use uninterned symbols (#:symbol) in package definitions"
   :severity :info
   :category :style
   :type :form)
  (:documentation "Rule to detect interned symbols in package definitions.
Flags :symbol where #:symbol should be used in defpackage :use, :export,
:import-from, :shadow, :shadowing-import-from, and :nicknames clauses."))

(defun extract-symbol-source-at (source-text line column)
  "Extract symbol source starting at LINE and COLUMN (0-based column)."
  (unless (plusp line)
    (return-from extract-symbol-source-at nil))
  (let ((line-start 0))
    (loop repeat (1- line)
          for newline = (position #\Newline source-text :start line-start)
          do (unless newline
               (return-from extract-symbol-source-at nil))
             (setf line-start (1+ newline)))
    (let ((line-text (subseq source-text line-start
                             (position #\Newline source-text :start line-start))))
      (when (< column (length line-text))
        (let ((result '())
              (quote-delimiter nil)
              (escaped nil))
          (loop for idx from column below (length line-text)
                for ch = (char line-text idx)
                do (cond
                     (escaped
                      (push ch result)
                      (setf escaped nil))
                     ((char= ch #\\)
                      (push ch result)
                      (setf escaped t))
                     ((and (null quote-delimiter)
                           (find ch '(#\Space #\Tab #\) #\( #\;) :test #'char=))
                      (return))
                     ((and (null quote-delimiter)
                           (find ch '(#\" #\|) :test #'char=))
                      (push ch result)
                      (setf quote-delimiter ch))
                     ((eql ch quote-delimiter)
                      (push ch result)
                      (return))
                     (t
                      (push ch result))))
          (when result
            (coerce (nreverse result) 'string)))))))

(defun get-source-text-for-expr (expr position-map source-text)
  "Extract original source text for EXPR using POSITION-MAP and SOURCE-TEXT."
  (when (and position-map source-text)
    (let ((pos (gethash expr position-map)))
      (when pos
        (extract-symbol-source-at source-text (car pos) (cdr pos))))))

(defun classify-symbol-type (symbol-expr source-text)
  "Classify SYMBOL-EXPR using parsed value and SOURCE-TEXT.
Returns one of :keyword, :qualified, :uninterned, :bare, :string-literal, or :unknown."
  (cond
    ;; Keywords are detectable from parsed form (start with :)
    ((and (stringp symbol-expr)
          (plusp (length symbol-expr))
          (char= (char symbol-expr 0) #\:))
     (if (position #\: symbol-expr :start 1)
         :qualified
         :keyword))
    ;; Bare symbols in current package (parser adds CURRENT: prefix)
    ((and (stringp symbol-expr)
          (>= (length symbol-expr) 8)
          (string= "CURRENT:" symbol-expr :end2 8))
     :bare)
    ;; Qualified symbols (pkg:foo) - has : not at start and not CURRENT:
    ((and (stringp symbol-expr)
          (position #\: symbol-expr :start 1))
     :qualified)
    ;; Need source text for remaining cases (e.g., uninterned symbols)
    ((or (null source-text) (zerop (length source-text)))
     :unknown)
    ;; String package designator
    ((char= (char source-text 0) #\")
     :string-literal)
    ;; Uninterned symbol
    ((and (>= (length source-text) 2)
          (string= "#:" source-text :end2 2))
     :uninterned)
    ;; Quoted symbols count as bare
    ((char= (char source-text 0) #\')
     :bare)
    ;; Default: bare symbol
    (t :bare)))

(defun symbol-type-description (symbol-type)
  "Human-readable description for SYMBOL-TYPE."
  (case symbol-type
    (:keyword "keyword")
    (:qualified "qualified")
    (:bare "bare symbol")
    (otherwise "unknown")))

(defun check-symbol-interned (symbol-expr context position-map source-text form file rule)
  "Check a single SYMBOL-EXPR in CONTEXT, returning violations if interned."
  (let* ((expr-source (get-source-text-for-expr symbol-expr position-map source-text))
         (symbol-type (classify-symbol-type symbol-expr expr-source)))
    (case symbol-type
      ((:uninterned :string-literal)
       nil)
      ((:keyword :qualified :bare)
       (multiple-value-bind (line column)
           (if position-map
               (parser:find-position symbol-expr position-map
                                     (parser:form-line form)
                                     (parser:form-column form))
               (values (parser:form-line form) (parser:form-column form)))
         (list (make-instance 'violation:violation
                              :rule (base:rule-name rule)
                              :file file
                              :line line
                              :column column
                              :end-line (parser:form-end-line form)
                              :end-column (parser:form-end-column form)
                              :message (format nil "Use uninterned symbol #:~A instead of ~A (~A) in ~A"
                                               (string-upcase (base:symbol-name-from-string symbol-expr))
                                               (or expr-source symbol-expr)
                                               (symbol-type-description symbol-type)
                                               context)
                              :severity (base:rule-severity rule)))))
      (otherwise
       nil))))

(defun check-clause-symbols (clause position-map source-text form file rule)
  "Check symbols within a DEFPACKAGE clause."
  (when (and (consp clause) (stringp (first clause)))
    (let ((keyword (first clause)))
      (cond
        ((string-equal keyword ":use")
         (loop for pkg in (rest clause)
               append (check-symbol-interned pkg ":use clause" position-map source-text form file rule)))
        ((string-equal keyword ":export")
         (loop for sym in (rest clause)
               append (check-symbol-interned sym ":export clause" position-map source-text form file rule)))
        ((string-equal keyword ":shadow")
         (loop for sym in (rest clause)
               append (check-symbol-interned sym ":shadow clause" position-map source-text form file rule)))
        ((string-equal keyword ":intern")
         (loop for sym in (rest clause)
               append (check-symbol-interned sym ":intern clause" position-map source-text form file rule)))
        ((string-equal keyword ":nicknames")
         (loop for sym in (rest clause)
               append (check-symbol-interned sym ":nicknames clause" position-map source-text form file rule)))
        ((or (string-equal keyword ":import-from")
             (string-equal keyword ":shadowing-import-from"))
         (let ((package (second clause))
               (symbols (cddr clause))
               (context (format nil "~A clause" keyword)))
           (append (check-symbol-interned package context position-map source-text form file rule)
                   (loop for sym in symbols
                         append (check-symbol-interned sym context position-map source-text form file rule)))))
        ((string-equal keyword ":local-nicknames")
         (loop for pair in (rest clause)
               append (when (and (consp pair) (= (length pair) 2))
                        (append (check-symbol-interned (first pair) ":local-nicknames clause"
                                                       position-map source-text form file rule)
                                (check-symbol-interned (second pair) ":local-nicknames clause"
                                                       position-map source-text form file rule)))))
        ;; UIOP-specific clauses
        ((member keyword '(":mix" ":reexport" ":use-reexport" ":unintern" ":recycle")
                 :test #'string-equal)
         (let ((context (format nil "~A clause" keyword)))
           (loop for sym in (rest clause)
                 append (check-symbol-interned sym context position-map source-text form file rule))))
        ;; Explicit skips
        ((or (string-equal keyword ":documentation")
             (string-equal keyword ":size"))
         nil)
        (t
         nil)))))

(defun check-defpackage-form (expr form file rule source-text position-map)
  "Check DEFPACKAGE or DEFINE-PACKAGE EXPR for interned symbols."
  (let ((violations (check-symbol-interned (second expr) "defpackage"
                                           position-map source-text form file rule)))
    (dolist (clause (cddr expr))
      (setf violations
            (nconc violations
                   (check-clause-symbols clause position-map source-text form file rule))))
    violations))

(defmethod base:check-form ((rule interned-package-symbol-rule) form file)
  "Detect interned symbols in package definitions."
  (check-type form parser:form)
  (check-type file pathname)

  (let ((expr (parser:form-expr form)))
    (cond
      ((defpackage-form-p expr)
       (let ((source-text (base:file-source-text file)))
         (check-defpackage-form expr form file rule source-text (parser:form-position-map form))))
      ((in-package-form-p expr)
       (let ((source-text (base:file-source-text file))
             (position-map (parser:form-position-map form)))
         (check-symbol-interned (second expr) "in-package"
                                position-map source-text form file rule)))
      (t nil))))

;;; Unused Local Nicknames Rule

(defclass unused-local-nicknames-rule (base:rule)
  ()
  (:default-initargs
   :name :unused-local-nicknames
   :description "Local nicknames in :local-nicknames should be used"
   :severity :warning
   :category :cleanliness
   :type :form)
  (:documentation "Rule to detect unused local nicknames in package definitions.
Flags nicknames declared in :local-nicknames that are never referenced
in the package's source code: the code after its in-package form in the
defpackage's file and, in every .lisp file of the project, the code after an
in-package form for the package."))

(defun local-nickname-needed-p (nickname code-forms project-root package-name)
  "Return true if the local NICKNAME is used as a package prefix in CODE-FORMS
or, in a .lisp file of the project at PROJECT-ROOT, in code read in
PACKAGE-NAME (after an in-package form for it): a package defined in one file
is often entered by other files."
  (or (find-nickname-references code-forms nickname)
      (and project-root
           (stringp package-name)
           (pkg-exports:package-prefix-referenced-p
            project-root package-name (base:symbol-name-from-string nickname)))))

(defun defpackage-code-forms (defpkg-form all-forms)
  "Return the forms after the first in-package form that follows DEFPKG-FORM
in ALL-FORMS (the code of the package in the defpackage's file), or NIL."
  (let* ((forms-after-defpkg (rest (member defpkg-form all-forms)))
         (in-package-tail (member-if (lambda (f) (in-package-form-p (parser:form-expr f)))
                                     forms-after-defpkg)))
    (rest in-package-tail)))

(defmethod base:check-form ((rule unused-local-nicknames-rule) form file)
  "Check for unused local nicknames in defpackage/define-package forms."
  (let ((expr (parser:form-expr form)))
    (when (defpackage-form-p expr)
      (let* ((text (base:file-source-text file))
             (all-forms (base:file-source-forms file text))
             (defpkg-form (find-if (lambda (f)
                                     (and (= (parser:form-line f) (parser:form-line form))
                                          (= (parser:form-column f) (parser:form-column form))))
                                   all-forms))
             (code-forms (when defpkg-form (defpackage-code-forms defpkg-form all-forms)))
             (position-map (when defpkg-form (parser:form-position-map defpkg-form))))

        ;; Only check if there's actual code after in-package (not a package-only file)
        (when code-forms
          (let* ((nicknames (extract-local-nicknames-with-exprs (parser:form-expr defpkg-form)))
                 (package-name (second (parser:form-expr defpkg-form)))
                 (project-root (when (and nicknames (stringp package-name))
                                 (pkg-exports:find-project-root-for-file file))))
            (loop for (nickname package nick-expr) in nicknames
                  unless (local-nickname-needed-p nickname code-forms
                                                  project-root package-name)
                    collect (multiple-value-bind (line column)
                                (if (and position-map nick-expr)
                                    (parser:find-position nick-expr position-map
                                                          (parser:form-line form)
                                                          (parser:form-column form))
                                    (values (parser:form-line form) (parser:form-column form)))
                              ;; Calculate end position for the specific nickname pair
                              (multiple-value-bind (end-line end-column)
                                  (find-list-end-position text line column)
                                (make-instance 'violation:violation
                                               :rule (base:rule-name rule)
                                               :file file
                                               :line line
                                               :column column
                                               :end-line (or end-line line)
                                               :end-column (or end-column (1+ column))
                                               :message (format nil "Local nickname '~A' (for ~A) is unused"
                                                                nickname package)
                                               :severity (base:rule-severity rule)))))))))))

(defun find-symbol-end-column (line-text start-col)
  "Find the end column of a symbol starting at START-COL in LINE-TEXT."
  (or (position-if (lambda (ch)
                     (or (char= ch #\Space)
                         (char= ch #\Tab)
                         (char= ch #\))
                         (char= ch #\Newline)))
                   line-text
                   :start start-col)
      (length line-text)))

(defun find-symbol-end-position (text line column)
  "Find the end position of a symbol starting at LINE/COLUMN in TEXT.
LINE is 1-indexed. Returns (values end-line end-column) where end-column
is the column after the last character of the symbol."
  (let* ((lines (uiop:split-string text :separator '(#\Newline)))
         (line-text (when (and (<= 1 line) (<= line (length lines)))
                      (nth (1- line) lines))))
    (when (and line-text (<= column (length line-text)))
      (let ((end-col (find-symbol-end-column line-text column)))
        (values line end-col)))))

(defun find-list-end-position (text line column)
  "Find the end position of a list starting at LINE/COLUMN in TEXT.
LINE is 1-indexed. The position should point to an opening paren.
Returns (values end-line end-column) where end-column is the column
after the closing paren."
  (let* ((lines (uiop:split-string text :separator '(#\Newline)))
         (num-lines (length lines))
         (paren-depth 0)
         (started nil))
    (loop for current-line from line to num-lines
          for line-text = (nth (1- current-line) lines)
          for start-col = (if (= current-line line) column 0)
          do (loop for col from start-col below (length line-text)
                   for ch = (char line-text col)
                   do (cond
                        ((char= ch #\()
                         (incf paren-depth)
                         (setf started t))
                        ((char= ch #\))
                         (decf paren-depth)
                         (when (and started (zerop paren-depth))
                           (return-from find-list-end-position
                             (values current-line (1+ col)))))))
          finally (return (values nil nil)))))

(defun make-single-line-deletion-fix (lines violation-line end-col)
  "Generate fix for deleting a single-line expression.
Handles moving trailing close parens to previous line if needed."
  (let* ((line-text (nth (1- violation-line) lines))
         (trailing-text (subseq line-text end-col)))
    (if (and (> (length trailing-text) 0)
             (find #\) trailing-text)
             (> violation-line 1))
        ;; Has trailing close parens - move them to previous line
        (let* ((prev-line (nth (- violation-line 2) lines))
               (trailing-comment-pos (base:find-comment-start trailing-text))
               (parens-only (string-trim '(#\Space #\Tab)
                                         (if trailing-comment-pos
                                             (subseq trailing-text 0 trailing-comment-pos)
                                             trailing-text)))
               (prev-comment-pos (base:find-comment-start prev-line))
               (prev-line-code (string-right-trim '(#\Space #\Tab)
                                                  (if prev-comment-pos
                                                      (subseq prev-line 0 prev-comment-pos)
                                                      prev-line)))
               (prev-line-comment (if prev-comment-pos
                                      (subseq prev-line prev-comment-pos)
                                      ""))
               (replacement (concatenate 'string
                                         prev-line-code
                                         parens-only
                                         (if (> (length prev-line-comment) 0)
                                             (concatenate 'string "  " prev-line-comment)
                                             "")
                                         (string #\Newline))))
          (violation:make-violation-fix
           :type :replace-form
           :start-line (1- violation-line)
           :end-line violation-line
           :replacement-content replacement))
        ;; No trailing close parens - delete entire line
        (violation:make-violation-fix
         :type :delete-range
         :start-line violation-line
         :start-column 0
         :end-line (1+ violation-line)
         :end-column 0))))

(defun local-nickname-pairs (defpkg-form file all-forms)
  "Return one plist per local nickname of DEFPKG-FORM: :line and :column of its
pair, :first-p (the pair is the first of its :local-nicknames clause), :next
(the plist of the pair after it in the clause) and :needed (the nickname is
used, see LOCAL-NICKNAME-NEEDED-P)."
  (let* ((expr (parser:form-expr defpkg-form))
         (position-map (parser:form-position-map defpkg-form))
         (code-forms (defpackage-code-forms defpkg-form all-forms))
         (package-name (second expr))
         (project-root (when (stringp package-name)
                         (pkg-exports:find-project-root-for-file file)))
         (result '()))
    (dolist (clause (cddr expr))
      (when (and (consp clause)
                 (stringp (first clause))
                 (string-equal (first clause) ":local-nicknames"))
        (let ((previous nil))
          (loop for pair in (rest clause)
                for first-p = t then nil
                do (when (and (consp pair) (= 2 (length pair)))
                     (multiple-value-bind (line column)
                         (if position-map
                             (parser:find-position pair position-map nil nil)
                             (values nil nil))
                       (let ((plist (list :line line :column column :first-p first-p
                                          :next nil
                                          :needed (local-nickname-needed-p
                                                   (first pair) code-forms
                                                   project-root package-name))))
                         (when previous
                           (setf (getf previous :next) plist))
                         (setf previous plist)
                         (push plist result))))))))
    (nreverse result)))

(defun local-nickname-lines-disabled-p (text pairs rule)
  "Return T if the line of one of PAIRS (see LOCAL-NICKNAME-PAIRS) is inside a
; mallet:disable region of RULE in TEXT: its violation is not reported, so the
nickname must be kept."
  (let ((directives (suppression:parse-comment-directives text)))
    (when directives
      (let ((intervals (suppression:build-disable-intervals
                        directives (1+ (count #\Newline text)))))
        (some (lambda (pair)
                (let ((line (getf pair :line)))
                  (and line (suppression:line-disabled-p intervals (base:rule-name rule) line))))
              pairs)))))

(defun next-token-position (lines line column)
  "Return the position (values line column) of the first character that is
not whitespace at or after LINE/COLUMN of LINES, or NIL at the end of LINES."
  (loop for current from line to (length lines)
        for text = (nth (1- current) lines)
        for start = (if (= current line) column 0)
        for found = (when (<= start (length text))
                      (position-if-not #'horizontal-whitespace-p text :start start))
        when found
          do (return-from next-token-position (values current found)))
  nil)

(defun pair-alone-on-line-p (line-text column end)
  "Return T if only whitespace precedes COLUMN in LINE-TEXT and only closing
parens, whitespace and a comment follow END."
  (let* ((after (subseq line-text end))
         (comment (base:find-comment-start after)))
    (and (every #'horizontal-whitespace-p (subseq line-text 0 column))
         (every (lambda (ch) (or (horizontal-whitespace-p ch) (char= ch #\))))
                (subseq after 0 comment)))))

(defun local-nickname-pair-fix (lines pair end-line end)
  "Return the fix removing the nickname PAIR (see LOCAL-NICKNAME-PAIRS), which
ends at END-LINE/END of LINES, when it shares its line with other code.

When the pair is the first of its clause and the next pair is kept, the pair
and the whitespace after it are deleted, so that the next pair takes its place
\(`(:local-nicknames (:x :cl)` + newline + `(:y :cl))` becomes
`(:local-nicknames (:y :cl))`).  Otherwise the pair and the whitespace before
it are deleted, as for an imported symbol (see TOKEN-DELETION-FIX): a fix never
reaches past the gap before its pair and the pair, so the fixes of several
pairs of one clause do not overlap."
  (let ((line (getf pair :line))
        (column (getf pair :column))
        (next (getf pair :next)))
    (multiple-value-bind (next-line next-column) (next-token-position lines end-line end)
      (if (and (getf pair :first-p)
               next
               (getf next :needed)
               next-line
               (eql next-line (getf next :line))
               (eql next-column (getf next :column)))
          (violation:make-violation-fix :type :delete-range
                                        :start-line line
                                        :start-column column
                                        :end-line next-line
                                        :end-column next-column)
          (token-deletion-fix lines line column end-line end)))))

(defmethod base:make-fix ((rule unused-local-nicknames-rule) text file violation)
  "Generate minimal fix for an unused local nickname.
When no nickname of the defpackage is used, the :local-nicknames clause is
deleted.  Otherwise a pair alone on its line is deleted with its line; a pair
that shares its line with other code (the clause keyword or another pair) is
deleted alone (see LOCAL-NICKNAME-PAIR-FIX).  Preserves comments, formatting,
and structural close parens."
  (check-type text string)

  ;; Extract the unused nickname from the violation message
  (let ((nickname (extract-unused-nickname-from-message (violation:violation-message violation))))
    (unless nickname
      (return-from base:make-fix nil))

    (let* ((all-forms (base:file-source-forms file text))
           (defpkg-form (find-if
                         (lambda (f)
                           (let ((expr (parser:form-expr f)))
                             (and (defpackage-form-p expr)
                                  (or
                                   (and (violation:violation-end-line violation)
                                        (= (parser:form-end-line f) (violation:violation-end-line violation))
                                        (= (parser:form-end-column f) (violation:violation-end-column violation)))
                                   (and (<= (parser:form-line f) (violation:violation-line violation))
                                        (>= (parser:form-end-line f) (violation:violation-line violation)))))))
                         all-forms)))
      (unless defpkg-form
        (return-from base:make-fix nil))

      (let* ((pairs (local-nickname-pairs defpkg-form file all-forms))
             (violation-line (violation:violation-line violation))
             (violation-col (violation:violation-column violation))
             (pair (find-if (lambda (p)
                              (and (eql (getf p :line) violation-line)
                                   (eql (getf p :column) violation-col)))
                            pairs))
             (lines (uiop:split-string text :separator '(#\Newline))))
        (unless pair
          (return-from base:make-fix nil))

        (cond
          ;; All nicknames unused (and none kept by a disable region): delete
          ;; the entire clause.  All violations get the same fix; the fixer
          ;; deduplicates.
          ((and (notany (lambda (p) (getf p :needed)) pairs)
                (not (local-nickname-lines-disabled-p text pairs rule)))
           (find-local-nicknames-clause-line-range text violation-line))

          (t
           (multiple-value-bind (end-line end-col)
               (base:find-expression-end-position text violation-line violation-col)
             (cond
               ((null end-line) nil)
               ;; Alone on its line: delete the line
               ((and (= violation-line end-line)
                     (pair-alone-on-line-p (nth (1- violation-line) lines)
                                           violation-col end-col))
                (make-single-line-deletion-fix lines violation-line end-col))
               ;; Shares its line with other code, or spans several lines
               (t
                (local-nickname-pair-fix lines pair end-line end-col))))))))))

;;; Unused Imported Symbols Rule

(defclass unused-imported-symbols-rule (base:rule)
  ()
  (:default-initargs
   :name :unused-imported-symbols
   :description "Imported symbols from :import-from should be used or re-exported"
   :severity :warning
   :category :cleanliness
   :type :form)
  (:documentation "Rule to detect imported symbols that are never used.
Flags symbols declared in :import-from that are neither referenced in the
package's code nor re-exported via :export.  The package's code is the code
after its in-package form in the defpackage's file and, in every .lisp file of
the project, the code after an in-package form for the package."))

(defun imported-symbol-needed-p (symbol code-forms exports project-root package-name)
  "Return true if the imported SYMBOL is referenced in CODE-FORMS, re-exported
\(member of EXPORTS), or referenced by a .lisp file of the project at
PROJECT-ROOT in code read in PACKAGE-NAME (after an in-package form for it):
a package defined in one file is often entered by other files (issue #13)."
  (or (find-symbol-references code-forms symbol)
      (member symbol exports :test #'string-equal)
      (and project-root
           (pkg-exports:package-symbol-referenced-p project-root package-name symbol))))

(defmethod base:check-form ((rule unused-imported-symbols-rule) form file)
  "Check for unused imported symbols in defpackage/define-package forms."
  (let ((expr (parser:form-expr form)))
    (when (defpackage-form-p expr)
      (let* ((text (base:file-source-text file))
             (all-forms (base:file-source-forms file text))
             (defpkg-line (parser:form-line form))
             (defpkg-col (parser:form-column form))
             (defpkg-pos (position-if
                          (lambda (f)
                            (and (= (parser:form-line f) defpkg-line)
                                 (= (parser:form-column f) defpkg-col)))
                          all-forms))
             (defpkg-form (when defpkg-pos (nth defpkg-pos all-forms)))
             (forms-after-defpkg (when defpkg-pos (nthcdr (1+ defpkg-pos) all-forms)))
             (in-package-pos (position-if
                              (lambda (f)
                                (let ((e (parser:form-expr f)))
                                  (and (consp e)
                                       (stringp (first e))
                                       (base:symbol-matches-p (first e) "IN-PACKAGE"))))
                              forms-after-defpkg))
             (code-forms (when in-package-pos
                           (nthcdr (1+ in-package-pos) forms-after-defpkg)))
             (position-map (when defpkg-form (parser:form-position-map defpkg-form))))

        ;; Only check if there's actual code after in-package (not a package-only file)
        (when code-forms
          (let* ((imports (extract-imported-symbols-with-exprs (parser:form-expr defpkg-form)))
                 (exports (extract-exports (parser:form-expr defpkg-form)))
                 (package-name (second (parser:form-expr defpkg-form)))
                 (project-root (when (stringp package-name)
                                 (pkg-exports:find-project-root-for-file file)))
                 (violations '()))
            (dolist (import imports)
              (let ((pkg (first import))
                    (symbols (second import)))
                (dolist (sym-data symbols)
                  (let ((sym (first sym-data))
                        (sym-expr (second sym-data)))
                    (unless (imported-symbol-needed-p sym code-forms exports
                                                      project-root package-name)
                      (multiple-value-bind (line column)
                          (if (and position-map sym-expr)
                              (parser:find-position sym-expr position-map
                                                    (parser:form-line form)
                                                    (parser:form-column form))
                              (values (parser:form-line form) (parser:form-column form)))
                        ;; Calculate end position for the specific symbol
                        (multiple-value-bind (end-line end-column)
                            (find-symbol-end-position text line column)
                          (push (make-instance 'violation:violation
                                               :rule (base:rule-name rule)
                                               :file file
                                               :line line
                                               :column column
                                               :end-line (or end-line line)
                                               :end-column (or end-column (1+ column))
                                               :message (format nil "Imported symbol '~A' from ~A is unused"
                                                                (base:symbol-name-from-string sym) pkg)
                                               :severity (base:rule-severity rule))
                                violations))))))))
            (nreverse violations)))))))

;;; Auto-fix: remove only the unused symbol token (and the whitespace around
;;; it) from the source text.  The :import-from clause and every paren are kept,
;;; even when the clause is left without symbols: with package-inferred-system,
;;; (:import-from #:pkg) still declares the dependency on PKG.

(defun horizontal-whitespace-p (ch)
  "Return T if CH is a space or a tab."
  (or (char= ch #\Space) (char= ch #\Tab)))

(defun symbol-token-name (token)
  "Return the symbol name written by TOKEN: #:foo, :foo, foo or \"FOO\" => foo."
  (string-trim "\"" (subseq token (cond ((and (>= (length token) 2)
                                              (string= "#:" token :end2 2))
                                         2)
                                        ((and (>= (length token) 1)
                                              (char= (char token 0) #\:))
                                         1)
                                        (t 0)))))

(defun import-symbol-deletion-fix (lines line column)
  "Return a :delete-range fix removing the symbol token at LINE/COLUMN of LINES
together with the whitespace that separates it from the previous token
\(see TOKEN-DELETION-FIX)."
  (token-deletion-fix lines line column
                      line (find-symbol-end-column (nth (1- line) lines) column)))

(defun token-deletion-fix (lines line column end-line end)
  "Return a :delete-range fix removing the token (a symbol or a list) from
LINE/COLUMN to END-LINE/END of LINES together with the whitespace that
separates it from the previous token.

Each fix deletes only the gap before its token and the token itself, so the
fixes computed for several symbols of one clause never overlap and can all be
applied: what followed the token (a space, the next symbol, closing parens or
a comment) then follows the previous token.  When the previous line ends with
a comment, the gap cannot be deleted (the code after the token would become
part of the comment): only the token is deleted, or, when nothing follows it
on its line, the token's line is joined to the end of the comment."
  (let ((line-text (nth (1- line) lines))
        (rest-blank-p (every #'horizontal-whitespace-p
                             (subseq (nth (1- end-line) lines) end))))
    (flet ((range (start-line start-column)
             (violation:make-violation-fix :type :delete-range
                                           :start-line start-line
                                           :start-column start-column
                                           :end-line end-line
                                           :end-column end)))
      ;; Find the previous non-whitespace character: PREV-LINE / PREV-COLUMN
      (let ((prev-line line)
            (prev-column (position-if-not #'horizontal-whitespace-p line-text
                                          :end column :from-end t)))
        (loop while (and (null prev-column) (> prev-line 1))
              do (decf prev-line)
                 (setf prev-column
                       (position-if-not #'horizontal-whitespace-p
                                        (nth (1- prev-line) lines)
                                        :from-end t)))
        (if (null prev-column)
            (range line column)
            (let ((comment-start (base:find-comment-start (nth (1- prev-line) lines))))
              (cond
                ;; Previous token: delete the gap after it and the token
                ((or (null comment-start) (< prev-column comment-start))
                 (range prev-line (1+ prev-column)))
                ;; After a comment, alone on its line: delete the line break
                ;; after the comment, the indentation and the token, so that
                ;; no blank line is left (nothing follows the token)
                (rest-blank-p
                 (range prev-line (length (nth (1- prev-line) lines))))
                ;; After a comment: delete the token only
                (t
                 (range line column)))))))))

(defmethod base:make-fix ((rule unused-imported-symbols-rule) text file violation)
  "Generate a fix for an unused imported symbol: remove that symbol's token only.
Preserves comments, formatting, the other symbols, and every paren."
  (declare (ignore file))
  (check-type text string)
  (let* ((symbol (extract-unused-symbol-from-message (violation:violation-message violation)))
         (lines (uiop:split-string text :separator '(#\Newline)))
         (line (violation:violation-line violation))
         (column (violation:violation-column violation))
         (line-text (when (<= 1 line (length lines)) (nth (1- line) lines))))
    ;; Only fix when the violation points at the token of the unused symbol
    (when (and symbol
               line-text
               (< column (length line-text))
               (string-equal (symbol-token-name
                              (subseq line-text column
                                      (find-symbol-end-column line-text column)))
                             symbol))
      (import-symbol-deletion-fix lines line column))))

;;; No Package Use Rule

(defclass no-package-use-rule (base:rule)
  ((allow
    :initarg :allow
    :initform '()
    :reader no-package-use-rule-allow
    :type list
    :documentation "Additional package names exempt from this rule.
Accepts string designators: strings, symbols, keywords, or uninterned symbols.
All values are normalized to uppercase strings at initialization."))
  (:default-initargs
   :name :no-package-use
   :description "Using :use in defpackage imports all exported symbols, making it hard to tell which symbols are actually used and risking symbol conflicts when the used package exports new symbols."
   :severity :warning
   :category :practice
   :type :form)
  (:documentation "Rule to detect :use clauses in package definitions.
Using :use imports all exported symbols from a package, which can cause
symbol conflicts and makes symbol provenance opaque. Use :local-nicknames
and explicit qualified references instead. Allows :use of standard CL
and test framework packages by default."))

(defmethod initialize-instance :after ((rule no-package-use-rule) &key)
  (setf (slot-value rule 'allow)
        (mapcar (lambda (x) (string-upcase (string x)))
                (slot-value rule 'allow))))

(defparameter *always-exempt-packages*
  '("CL" "COMMON-LISP" "COALTON" "COALTON-PRELUDE")
  "Package names that are always exempt from the no-package-use rule.")

(defun package-exempt-p (pkg-name rule)
  "Return T if PKG-NAME (already normalized/uppercased) is exempt from the no-package-use rule.
A package is exempt if it is in *always-exempt-packages*, *known-test-frameworks*, or the
rule's :allow list."
  (or (member pkg-name *always-exempt-packages* :test #'string=)
      (member pkg-name base:*known-test-frameworks* :test #'string=)
      (member pkg-name (no-package-use-rule-allow rule) :test #'string=)))

(defmethod base:check-form ((rule no-package-use-rule) form file)
  "Detect :use of non-exempt packages in defpackage forms.
Emits one violation per :use clause listing all non-exempt packages found."
  (let ((expr (parser:form-expr form)))
    (when (defpackage-form-p expr)
      (let ((position-map (parser:form-position-map form))
            (violations '()))
        (dolist (clause (cddr expr))
          (when (and (consp clause)
                     (stringp (first clause))
                     (string-equal (first clause) ":use"))
            (let ((non-exempt
                    (loop for pkg in (rest clause)
                          for pkg-name = (string-upcase (base:symbol-name-from-string pkg))
                          unless (package-exempt-p pkg-name rule)
                            collect pkg)))
              (when non-exempt
                ;; Position at the first non-exempt package in the clause.
                ;; first-pkg is the original expression object from the parsed AST
                ;; (not a derived string), so the gethash identity lookup in
                ;; find-position is valid — same pattern as unused-local-nicknames-rule.
                (let ((first-pkg (first non-exempt)))
                  (multiple-value-bind (line column)
                      (if (and position-map first-pkg)
                          (parser:find-position first-pkg position-map
                                                (parser:form-line form)
                                                (parser:form-column form))
                          (values (parser:form-line form) (parser:form-column form)))
                    (push (make-instance 'violation:violation
                                         :rule (base:rule-name rule)
                                         :file file
                                         :line line
                                         :column column
                                         :end-line line
                                         :end-column (1+ column)
                                         :message (format nil "Avoid :use of ~{~A~^, ~}; prefer :import-from or :local-nicknames"
                                                          (mapcar #'base:symbol-name-from-string non-exempt))
                                         :severity (base:rule-severity rule))
                          violations)))))))
        (nreverse violations)))))

;;; Helper Functions

(defun extract-local-nicknames-with-exprs (defpackage-form)
  "Extract local nicknames from a defpackage form.
Returns list of (nickname package nick-expr) tuples where nick-expr is the actual sub-expression."
  (let ((nicknames '()))
    (dolist (clause (cddr defpackage-form))
      (when (and (consp clause)
                 (stringp (first clause))
                 (string-equal (first clause) ":local-nicknames"))
        (dolist (pair (rest clause))
          (when (and (consp pair) (= 2 (length pair)))
            ;; pair is the actual sub-expression like (#:a #:alexandria)
            (push (list (first pair) (second pair) pair) nicknames)))))
    (nreverse nicknames)))

(defun extract-imported-symbols-with-exprs (defpackage-form)
  "Extract imported symbols from a defpackage form.
Returns list of (package symbols) where symbols is a list of (symbol expr) tuples."
  (let ((imports '()))
    (dolist (clause (cddr defpackage-form))
      (when (and (consp clause)
                 (stringp (first clause))
                 (string-equal (first clause) ":import-from"))
        (let ((pkg (second clause))
              (syms (loop for sym in (cddr clause)
                          collect (list sym sym))))  ; (symbol expr) - expr is just the symbol itself
          (push (list pkg syms) imports))))
    (nreverse imports)))

(defun extract-exports (defpackage-form)
  "Extract exported symbols from defpackage form.
Returns list of symbol names."
  (let ((exports '()))
    (dolist (clause (cddr defpackage-form))
      (when (and (consp clause)
                 (stringp (first clause))
                 (string-equal (first clause) ":export"))
        (setf exports (append exports (rest clause)))))
    exports))

(defun find-nickname-references (forms nickname)
  "Find references to a nickname in forms.
Looks for 'nickname:*' patterns.  NICKNAME is the designator as written in
the :local-nicknames clause: #:a, :a or a all name the nickname A.
Returns list of strings where nickname was found."
  (let ((references '())
        (nickname (base:symbol-name-from-string nickname)))
    (dolist (form forms)
      (base:traverse-expr (parser:form-expr form)
                          (lambda (expr)
                            (when (and (stringp expr)
                                       (position #\: expr :test #'char=))
                              (let ((colon-pos (position #\: expr :test #'char=)))
                                (when (string-equal (subseq expr 0 colon-pos)
                                                    nickname)
                                  (push expr references)))))))
    references))

(defun find-symbol-references (forms symbol)
  "Find references to a symbol in forms.
Looks for 'CURRENT:symbol', 'package:symbol', or unqualified 'symbol'.
Case-insensitive comparison.
Returns list of strings where symbol was found."
  (let ((references '()))
    (dolist (form forms)
      (base:traverse-expr (parser:form-expr form)
                          (lambda (expr)
                            (when (and (stringp expr)
                                       (string-equal (base:symbol-name-from-string expr) symbol))
                              (push expr references)))))
    references))

;;; Defpackage Modification Helpers for Auto-Fix

(defun extract-unused-nickname-from-message (message)
  "Extract the unused nickname from a violation message.
Message format: \"Local nickname 'NICK' (for PACKAGE) is unused\"
Returns the nickname as a string (uppercase), or NIL if not found."
  (let* ((start (search "Local nickname '" message))
         (end (when start (search "'" message :start2 (+ start 16)))))
    (when (and start end)
      (string-upcase (subseq message (+ start 16) end)))))

(defun extract-unused-symbol-from-message (message)
  "Extract the unused symbol from a violation message.
Message format: \"Imported symbol 'SYM' from PKG is unused\"
Returns the symbol as a string (uppercase), or NIL if not found."
  (let* ((start (search "Imported symbol '" message))
         (end (when start (search "'" message :start2 (+ start 17)))))
    (when (and start end)
      (string-upcase (subseq message (+ start 17) end)))))

(defun remove-local-nickname (defpackage-form nickname)
  "Remove a local nickname from a defpackage form.
DEFPACKAGE-FORM - The parsed defpackage S-expression
NICKNAME - The nickname to remove (string, case-insensitive)

Returns the modified defpackage form, or NIL if nickname not found."
  (let ((modified nil)
        (found nil))
    (cons (first defpackage-form)  ; defpackage
          (cons (second defpackage-form)  ; package name
                (loop for clause in (cddr defpackage-form)
                      collect (if (and (consp clause)
                                       (stringp (first clause))
                                       (string-equal (first clause) ":local-nicknames"))
                                  ;; This is the :local-nicknames clause
                                  (let ((filtered-nicknames
                                          (loop for pair in (rest clause)
                                                unless (and (consp pair)
                                                            (stringp (first pair))
                                                            (string-equal
                                                             (string-trim "#:" (first pair))
                                                             (string-trim "#:" nickname)))
                                                  collect pair
                                                else do (setf found t))))
                                    (setf modified t)
                                    ;; If there are remaining nicknames, keep the clause
                                    ;; Otherwise, don't include it (remove empty clause)
                                    (when filtered-nicknames
                                      (cons ":local-nicknames" filtered-nicknames)))
                                  ;; Not the :local-nicknames clause, keep as-is
                                  clause))))))

(defun remove-imported-symbol (defpackage-form symbol package)
  "Remove an imported symbol from a defpackage form.
DEFPACKAGE-FORM - The parsed defpackage S-expression
SYMBOL - The symbol to remove (string, case-insensitive)
PACKAGE - The package it's imported from (string, case-insensitive)

Returns the modified defpackage form, or NIL if symbol not found."
  (let ((modified nil)
        (found nil))
    (cons (first defpackage-form)  ; defpackage
          (cons (second defpackage-form)  ; package name
                (loop for clause in (cddr defpackage-form)
                      collect (if (and (consp clause)
                                       (stringp (first clause))
                                       (string-equal (first clause) ":import-from"))
                                  ;; This is an :import-from clause
                                  (let ((pkg-name (second clause))
                                        (symbols (cddr clause)))
                                    (if (string-equal (string-trim "#:" pkg-name)
                                                      (string-trim "#:" package))
                                        ;; This is the package we're looking for
                                        (let ((filtered-symbols
                                                (loop for sym in symbols
                                                      unless (and (stringp sym)
                                                                  (string-equal
                                                                   (string-trim "#:" sym)
                                                                   (string-trim "#:" symbol)))
                                                        collect sym
                                                      else do (setf found t))))
                                          (setf modified t)
                                          ;; If there are remaining symbols, keep the clause
                                          ;; Otherwise, don't include it (remove empty clause)
                                          (when filtered-symbols
                                            (list* ":import-from" pkg-name filtered-symbols)))
                                        ;; Different package, keep as-is
                                        clause))
                                  ;; Not an :import-from clause, keep as-is
                                  clause))))))

;;; Defpackage-Specific Helpers

(defun count-local-nicknames (defpackage-expr)
  "Count how many local nicknames are in DEFPACKAGE-EXPR."
  (let ((count 0))
    (dolist (clause (cddr defpackage-expr))
      (when (and (consp clause)
                 (stringp (first clause))
                 (string-equal (first clause) ":local-nicknames"))
        (setf count (length (rest clause)))))
    count))

(defun is-last-nickname-line-p (text violation-line)
  "Check if VIOLATION-LINE is the last nickname in the :local-nicknames clause.
This is used to ensure only one fix deletes the entire clause when all are unused."
  (multiple-value-bind (clause-start clause-end)
      (base:find-clause-boundaries text violation-line ":local-nicknames")
    (unless (and clause-start clause-end)
      (return-from is-last-nickname-line-p nil))

    ;; Find the last line within the clause that contains a nickname pattern "(#:"
    (let ((lines (uiop:split-string text :separator '(#\Newline)))
          (last-nickname-line nil))
      (loop for line-num from clause-end downto (1+ clause-start)
            for line-text = (nth (1- line-num) lines)
            when (search "(#:" line-text)
              do (setf last-nickname-line line-num)
                 (return))

      ;; Check if violation-line is the last nickname line
      (and last-nickname-line (= violation-line last-nickname-line)))))

(defun find-local-nicknames-clause-line-range (text violation-line)
  "Find the line range of the :local-nicknames clause containing VIOLATION-LINE.
Returns a violation-fix to delete those lines, or NIL if not found.
Uses the generic base:find-clause-line-range helper."
  (base:find-clause-line-range text violation-line ":local-nicknames"))

;;; Package Per File Rule

(defclass one-package-per-file-rule (base:rule)
  ((files-with-defpackage
    :initform (make-hash-table :test 'equal)
    :accessor rule-files-with-defpackage
    :documentation "Set of file namestrings that contain a defpackage or define-package form.
Populated incrementally as forms are checked, so no file re-reading is needed."))
  (:default-initargs
   :name :one-package-per-file
   :description "Each file should define its own package with defpackage before in-package"
   :severity :info
   :category :style
   :type :form)
  (:documentation "Rule to detect files that use in-package without a defpackage.
Flags files where in-package is used but no preceding defpackage or uiop:define-package
is present in the same file. Each file should define and switch to its own package."))

(defmethod base:check-form ((rule one-package-per-file-rule) form file)
  "Detect in-package without a corresponding defpackage earlier in the same file.
Relies on forms being processed in file order: a defpackage seen before an in-package
marks the file as valid; an in-package with no prior defpackage is a violation."
  (check-type form parser:form)
  (check-type file pathname)

  (let ((expr (parser:form-expr form))
        (file-key (namestring file)))
    (cond
      ((defpackage-form-p expr)
       ;; Record that this file defines a package; no violation for defpackage itself.
       (setf (gethash file-key (rule-files-with-defpackage rule)) t)
       nil)
      ((in-package-form-p expr)
       ;; Flag if no defpackage has been seen yet for this file.
       (unless (gethash file-key (rule-files-with-defpackage rule))
         (list (make-instance 'violation:violation
                              :rule (base:rule-name rule)
                              :file file
                              :line (parser:form-line form)
                              :column (parser:form-column form)
                              :end-line (parser:form-end-line form)
                              :end-column (parser:form-end-column form)
                              :message "File uses in-package without a defpackage in the same file; each file should define its own package"
                              :severity (base:rule-severity rule)))))
      (t nil))))
