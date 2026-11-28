;; Tests for the :missing-else rule (formerly :if-without-else).
;; The file and package retain the old name to avoid an mallet.asd rename.
(defpackage #:mallet/tests/rules/if-without-else
  (:use #:cl
        #:rove)
  (:local-nicknames
   (#:rules #:mallet/rules)
   (#:parser #:mallet/parser)
   (#:violation #:mallet/violation)))
(in-package #:mallet/tests/rules/if-without-else)

(deftest if-without-else-valid
  (testing "Valid: if with else clause"
    (let* ((code "(if condition
                     (do-something)
                     (do-else))")
           (forms (parser:parse-forms code #p"test.lisp"))
           (rule (make-instance 'rules:if-without-else-rule))
           (violations (rules:check-form rule (first forms) #p"test.lisp")))
      (ok (null violations))))

  (testing "Valid: when instead of if without else"
    (let* ((code "(when condition
                     (do-something))")
           (forms (parser:parse-forms code #p"test.lisp"))
           (rule (make-instance 'rules:if-without-else-rule))
           (violations (rules:check-form rule (first forms) #p"test.lisp")))
      (ok (null violations))))

  (testing "Valid: unless instead of if without else"
    (let* ((code "(unless condition
                     (do-something))")
           (forms (parser:parse-forms code #p"test.lisp"))
           (rule (make-instance 'rules:if-without-else-rule))
           (violations (rules:check-form rule (first forms) #p"test.lisp")))
      (ok (null violations))))

  (testing "Valid: quoted list with string \"IF\" should not trigger"
    (let* ((code "(defun conditional-p (head)
                     (member head '(\"IF\" \"WHEN\" \"UNLESS\") :test #'string-equal))")
           (forms (parser:parse-forms code #p"test.lisp"))
           (rule (make-instance 'rules:if-without-else-rule))
           (violations (rules:check-form rule (first forms) #p"test.lisp")))
      (ok (null violations))))

  (testing "Valid: quoted list with symbols should not trigger"
    (let* ((code "(defun form-types ()
                     '(IF WHEN UNLESS))")
           (forms (parser:parse-forms code #p"test.lisp"))
           (rule (make-instance 'rules:if-without-else-rule))
           (violations (rules:check-form rule (first forms) #p"test.lisp")))
      (ok (null violations))))

  (testing "Valid: string literal in code should not trigger"
    (let* ((code "(defun test ()
                     (list \"IF\" \"WHEN\"))")
           (forms (parser:parse-forms code #p"test.lisp"))
           (rule (make-instance 'rules:if-without-else-rule))
           (violations (rules:check-form rule (first forms) #p"test.lisp")))
      (ok (null violations))))

  (testing "Valid: macro argument with string literals should not trigger"
    (let* ((code "(defmacro with-quote (form)
                     `(list ,@form))
                   (defun test ()
                     (with-quote (\"IF\" \"WHEN\" \"UNLESS\")))")
           (forms (parser:parse-forms code #p"test.lisp"))
           (rule (make-instance 'rules:if-without-else-rule)))
      ;; Check both the defmacro and defun forms
      (dolist (form forms)
        (let ((violations (rules:check-form rule form #p"test.lisp")))
          (ok (null violations)))))))

(deftest if-without-else-invalid
  (testing "Invalid: if without else clause"
    (let* ((code "(if condition
                     (do-something))")
           (forms (parser:parse-forms code #p"test.lisp"))
           (rule (make-instance 'rules:if-without-else-rule))
           (violations (rules:check-form rule (first forms) #p"test.lisp")))
      (ok (= (length violations) 1))
      (ok (eq (violation:violation-rule (first violations)) :missing-else))
      (ok (string= (violation:violation-message (first violations))
                   "Use 'when' or 'unless' instead of 'if' without else clause"))))

  (testing "Invalid: nested if without else"
    (let* ((code "(defun foo (x)
                     (if (> x 0)
                         (print x)))")
           (forms (parser:parse-forms code #p"test.lisp"))
           (rule (make-instance 'rules:if-without-else-rule))
           ;; Check the defun form - rule should recurse into nested forms
           (violations (rules:check-form rule (first forms) #p"test.lisp")))
      (ok (= (length violations) 1))
      (ok (eq (violation:violation-rule (first violations)) :missing-else)))))

(deftest if-without-else-case-clauses
  (testing "Valid: CASE clause whose key is the keyword :IF"
    (let* ((code "(defun branch (node)
                     (case (car node)
                       (:if
                        (print 1)
                        (print 2))
                       (t nil)))")
           (forms (parser:parse-forms code #p"test.lisp"))
           (rule (make-instance 'rules:if-without-else-rule))
           (violations (rules:check-form rule (first forms) #p"test.lisp")))
      (ok (null violations))))

  (testing "Valid: CASE clause whose key is the symbol IF"
    (let* ((code "(defun branch (op)
                     (ecase op
                       (if (print 1) (print 2))
                       ((when unless) (print 3))))")
           (forms (parser:parse-forms code #p"test.lisp"))
           (rule (make-instance 'rules:if-without-else-rule))
           (violations (rules:check-form rule (first forms) #p"test.lisp")))
      (ok (null violations))))

  (testing "Valid: a list headed by :IF in data"
    (let* ((code "(defun f () (list (list :if 1 2)))")
           (forms (parser:parse-forms code #p"test.lisp"))
           (rule (make-instance 'rules:if-without-else-rule))
           (violations (rules:check-form rule (first forms) #p"test.lisp")))
      (ok (null violations))))

  (testing "Invalid: IF without else inside a CASE clause body and keyform"
    (let* ((code "(defun branch (node)
                     (case (if node (car node))
                       (:if (if node (print 1)))
                       (t nil)))")
           (forms (parser:parse-forms code #p"test.lisp"))
           (rule (make-instance 'rules:if-without-else-rule))
           (violations (rules:check-form rule (first forms) #p"test.lisp")))
      (ok (= (length violations) 2)))))

(deftest if-without-else-dotted-case-clauses
  (testing "A CASE form with a dotted clause list is checked without error"
    (let* ((code "(defun f (x) (case x (1 (if x 1)) . more))")
           (forms (parser:parse-forms code #p"test.lisp"))
           (rule (make-instance 'rules:if-without-else-rule)))
      (ok (listp (rules:check-form rule (first forms) #p"test.lisp"))))))
