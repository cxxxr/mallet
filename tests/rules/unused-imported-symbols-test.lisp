(defpackage #:mallet/tests/rules/unused-imported-symbols
  (:use #:cl #:rove)
  (:local-nicknames
   (#:rules #:mallet/rules)
   (#:parser #:mallet/parser)
   (#:config #:mallet/config)
   (#:engine #:mallet/engine)
   (#:fixer #:mallet/fixer)
   (#:violation #:mallet/violation)))
(in-package #:mallet/tests/rules/unused-imported-symbols)

(defmacro with-test-file ((tmpfile-var code) &body body)
  "Helper macro to create temporary file with CODE and clean up after."
  `(uiop:with-temporary-file (:stream stream :pathname ,tmpfile-var
                              :type "lisp" :keep t)
     (write-string ,code stream)
     (finish-output stream)
     ,@body))

(deftest unused-imported-symbols-valid
  (testing "Valid: all imported symbols are used"
    (with-test-file (tmpfile "(defpackage #:test-package
                                 (:use #:cl)
                                 (:import-from #:some-package
                                  #:imported-symbol
                                  #:another-symbol)
                                 (:export #:foo))
                               (in-package #:test-package)
                               (defun foo ()
                                 (imported-symbol))
                               (defun bar ()
                                 (another-symbol))")
      (let* ((text (uiop:read-file-string tmpfile))
             (forms (parser:parse-forms text tmpfile))
             (rule (make-instance 'rules:unused-imported-symbols-rule))
             (violations (rules:check-form rule (first forms) tmpfile)))
        (ok (null violations)))))

  (testing "Valid: imported symbol is re-exported"
    (with-test-file (tmpfile "(defpackage #:test-package
                                 (:use #:cl)
                                 (:import-from #:some-package
                                  #:imported-symbol
                                  #:another-symbol)
                                 (:export #:imported-symbol))
                               (in-package #:test-package)
                               (defun foo ()
                                 (another-symbol))")
      (let* ((text (uiop:read-file-string tmpfile))
             (forms (parser:parse-forms text tmpfile))
             (rule (make-instance 'rules:unused-imported-symbols-rule))
             (violations (rules:check-form rule (first forms) tmpfile)))
        ;; Should not report 'imported-symbol' as unused because it's re-exported
        (ok (null violations)))))

  (testing "Valid: package-only file (no code after in-package)"
    (with-test-file (tmpfile "(defpackage #:test-package
                                 (:use #:cl)
                                 (:import-from #:some-package
                                  #:imported-symbol
                                  #:another-symbol)
                                 (:export #:foo))
                               (in-package #:test-package)")
      (let* ((text (uiop:read-file-string tmpfile))
             (forms (parser:parse-forms text tmpfile))
             (rule (make-instance 'rules:unused-imported-symbols-rule))
             (violations (rules:check-form rule (first forms) tmpfile)))
        ;; Should not report violations for package-only files
        (ok (null violations)))))

  (testing "Valid: no imported symbols"
    (with-test-file (tmpfile "(defpackage #:test-package
                                 (:use #:cl)
                                 (:export #:foo))
                               (in-package #:test-package)
                               (defun foo () 42)")
      (let* ((text (uiop:read-file-string tmpfile))
             (forms (parser:parse-forms text tmpfile))
             (rule (make-instance 'rules:unused-imported-symbols-rule))
             (violations (rules:check-form rule (first forms) tmpfile)))
        (ok (null violations)))))

  (testing "Valid: imported symbol used only under #-feature (issue #12)"
    (with-test-file (tmpfile "(defpackage #:test-package
                                 (:use #:cl)
                                 (:import-from #:alexandria
                                  #:ensure-list
                                  #:flatten))
                               (in-package #:test-package)
                               (defun baz (x) (flatten x))
                               #-clysm
                               (defun bar (x) (ensure-list x))")
      (let* ((text (uiop:read-file-string tmpfile))
             (forms (parser:parse-forms text tmpfile))
             (rule (make-instance 'rules:unused-imported-symbols-rule))
             (violations (rules:check-form rule (first forms) tmpfile)))
        (ok (null violations))))))

(deftest unused-imported-symbols-invalid
  (testing "Invalid: unused imported symbol"
    (with-test-file (tmpfile "(defpackage #:test-package
                                 (:use #:cl)
                                 (:import-from #:some-package
                                  #:imported-symbol
                                  #:another-symbol)
                                 (:export #:foo))
                               (in-package #:test-package)
                               (defun foo ()
                                 (imported-symbol))")
      (let* ((text (uiop:read-file-string tmpfile))
             (forms (parser:parse-forms text tmpfile))
             (rule (make-instance 'rules:unused-imported-symbols-rule))
             (violations (rules:check-form rule (first forms) tmpfile)))
        ;; Should report 'another-symbol' as unused
        (ok (= (length violations) 1))
        (ok (eq (violation:violation-rule (first violations)) :unused-imported-symbols))
        (ok (search "Imported symbol 'another-symbol'" (violation:violation-message (first violations))))
        (ok (search "some-package" (violation:violation-message (first violations)))))))

  (testing "Invalid: multiple unused imported symbols from one package"
    (with-test-file (tmpfile "(defpackage #:test-package
                                 (:use #:cl)
                                 (:import-from #:some-package
                                  #:imported-symbol
                                  #:another-symbol
                                  #:third-symbol)
                                 (:export #:foo))
                               (in-package #:test-package)
                               (defun foo ()
                                 (imported-symbol))")
      (let* ((text (uiop:read-file-string tmpfile))
             (forms (parser:parse-forms text tmpfile))
             (rule (make-instance 'rules:unused-imported-symbols-rule))
             (violations (rules:check-form rule (first forms) tmpfile)))
        ;; Should report 'another-symbol' and 'third-symbol' as unused
        (ok (= (length violations) 2))
        (ok (every (lambda (v) (eq (violation:violation-rule v) :unused-imported-symbols))
                   violations)))))

  (testing "Invalid: unused imports from multiple packages"
    (with-test-file (tmpfile "(defpackage #:test-package
                                 (:use #:cl)
                                 (:import-from #:some-package
                                  #:imported-symbol
                                  #:another-symbol)
                                 (:import-from #:other-package
                                  #:other-symbol)
                                 (:export #:foo))
                               (in-package #:test-package)
                               (defun foo ()
                                 (imported-symbol))")
      (let* ((text (uiop:read-file-string tmpfile))
             (forms (parser:parse-forms text tmpfile))
             (rule (make-instance 'rules:unused-imported-symbols-rule))
             (violations (rules:check-form rule (first forms) tmpfile)))
        ;; Should report 'another-symbol' and 'other-symbol' as unused
        (ok (= (length violations) 2))
        (ok (every (lambda (v) (eq (violation:violation-rule v) :unused-imported-symbols))
                   violations)))))

  (testing "Invalid: all imported symbols unused (none re-exported)"
    (with-test-file (tmpfile "(defpackage #:test-package
                                 (:use #:cl)
                                 (:import-from #:some-package
                                  #:imported-symbol
                                  #:another-symbol)
                                 (:export #:foo))
                               (in-package #:test-package)
                               (defun foo ()
                                 42)")
      (let* ((text (uiop:read-file-string tmpfile))
             (forms (parser:parse-forms text tmpfile))
             (rule (make-instance 'rules:unused-imported-symbols-rule))
             (violations (rules:check-form rule (first forms) tmpfile)))
        ;; Should report both symbols as unused
        (ok (= (length violations) 2))))))

(deftest unused-imported-symbols-severity
  (testing "Rule has :warning severity"
    (let ((rule (make-instance 'rules:unused-imported-symbols-rule)))
      (ok (eq (rules:rule-severity rule) :warning)))))

(defun fix-code (code &optional extra-rules)
  "Lint CODE with unused-imported-symbols (and EXTRA-RULES, rule keywords),
apply the fixes with the fixer and return
(values fixed-text unused-import-violation-count)."
  (with-test-file (tmpfile code)
    (let* ((config (config:make-config
                    :rules (cons (make-instance 'rules:unused-imported-symbols-rule)
                                 (mapcar #'rules:make-rule extra-rules))))
           (violations (engine:lint-file tmpfile :config config)))
      (fixer:apply-fixes-to-file tmpfile (remove-if-not #'violation:violation-fix violations))
      (values (uiop:read-file-string tmpfile)
              (count :unused-imported-symbols violations :key #'violation:violation-rule)))))

(defun readable-p (text)
  "Return T if TEXT reads as a sequence of complete forms."
  (multiple-value-bind (forms errors) (parser:parse-forms text #p"fixed.lisp")
    (declare (ignore forms))
    (null errors)))

(deftest unused-imported-symbols-autofix
  (testing "Auto-fix deletes only the unused symbol line"
    (multiple-value-bind (result count)
        (fix-code "(defpackage #:test-package
  (:use #:cl)
  (:import-from #:alexandria
                #:hash-table-keys
                #:hash-table-values)
  (:export #:config))
(in-package #:test-package)
(defun config ()
  (hash-table-keys (make-hash-table)))")
      (ok (= count 1))
      (ok (search "(:import-from #:alexandria
                #:hash-table-keys)
  (:export #:config))" result)
          "Should remove the symbol and keep the closing paren")
      (ok (readable-p result))))

  (testing "Auto-fix preserves comments"
    (multiple-value-bind (result count)
        (fix-code "(defpackage #:test-package
  (:use #:cl)  ; Common Lisp
  (:import-from #:alexandria
                #:hash-table-keys  ; Used
                #:hash-table-values)  ; Unused
  (:export #:config))  ; Public API
(in-package #:test-package)
(defun config ()
  (hash-table-keys (make-hash-table)))")
      (ok (= count 1))
      (ok (search "; Common Lisp" result) "Should preserve comment on :use line")
      (ok (search "; Used" result) "Should preserve comment on remaining symbol")
      (ok (search "; Public API" result) "Should preserve comment on :export line")
      (ok (not (search "hash-table-values" result)) "Should remove unused symbol")
      (ok (readable-p result))))

  (testing "Auto-fix keeps the :import-from clause when its last symbol is deleted"
    (multiple-value-bind (result count)
        (fix-code "(defpackage #:test-package
  (:use #:cl)
  (:import-from #:alexandria
                #:hash-table-keys)
  (:export #:foo))
(in-package #:test-package)
(defun foo () 42)")
      (ok (= count 1))
      (ok (search "(:import-from #:alexandria)" result)
          "The clause still declares the dependency")
      (ok (not (search "hash-table-keys" result)))
      (ok (search "(:export #:foo))" result))
      (ok (readable-p result))))

  (testing "Auto-fix keeps used symbols and parens of the clause and the defpackage"
    (multiple-value-bind (result count)
        (fix-code "(defpackage :p
  (:use :cl)
  (:import-from :q #:a #:b
                #:c)
  (:import-from :r #:d))
(in-package :p)
(defun f () (a))")
      (ok (= count 3))
      (ok (equal (string-right-trim '(#\Newline) result) "(defpackage :p
  (:use :cl)
  (:import-from :q #:a)
  (:import-from :r))
(in-package :p)
(defun f () (a))"))
      (ok (readable-p result))))

  (testing "Auto-fix of symbols at the start of a continuation line does not join tokens"
    (multiple-value-bind (result count)
        (fix-code "(defpackage :p
  (:use :cl)
  (:import-from :q #:parse #:hunks
                                   #:line-text
                #:old-no #:new-no #:additions)
  (:export #:f))
(in-package :p)
(defun f () (list (parse) (hunks) (line-text) (additions)))")
      (ok (= count 2))
      (ok (search "#:line-text #:additions)" result)
          "The remaining symbols stay separated")
      (ok (not (search "old-no" result)))
      (ok (not (search "new-no" result)))
      (ok (readable-p result))))

  (testing "Auto-fix of symbols after a comment does not comment out code"
    (multiple-value-bind (result count)
        (fix-code "(defpackage :p
  (:use :cl)
  (:import-from :b #:x #:y #:z
                #:w ; comment
                #:v
                #:u)
  (:export #:f))
(in-package :p)
(defun f () (list (y) (v)))")
      (ok (= count 4))
      (ok (search "(:import-from :b #:y ; comment
                #:v)" result))
      (ok (readable-p result))))

  (testing "Auto-fix after a comment does not leave a blank line"
    (multiple-value-bind (result count)
        (fix-code "(defpackage :p
  (:use :cl)
  (:import-from :b #:w ; comment
                #:v
                #:u)
  (:export #:f))
(in-package :p)
(defun f () (list (w) (u)))")
      (ok (= count 1))
      (ok (search "(:import-from :b #:w ; comment
                #:u)" result))
      (ok (readable-p result))))

  (testing "Auto-fix together with an overlapping trailing-whitespace fix keeps parens"
    (multiple-value-bind (result count)
        (fix-code (format nil "(defpackage :p
  (:use :cl)
  (:import-from :q #:a   ~%                #:b)
  (:export #:f))
(in-package :p)
(defun f () (a))") '(:trailing-whitespace))
      (ok (= count 1))
      (ok (search "(:import-from :q #:a)" result))
      (ok (readable-p result))))

  (testing "Auto-fix handles multiple unused symbols"
    (multiple-value-bind (result count)
        (fix-code "(defpackage #:test-package
  (:use #:cl)
  (:import-from #:alexandria
                #:hash-table-keys
                #:hash-table-values
                #:hash-table-count)
  (:export #:config))
(in-package #:test-package)
(defun config ()
  (hash-table-keys (make-hash-table)))")
      (ok (= count 2))
      (ok (search "(:import-from #:alexandria
                #:hash-table-keys)
  (:export #:config))" result))
      (ok (readable-p result)))))
