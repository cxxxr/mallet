(defpackage #:mallet/tests/rules/needless-let-star
  (:use #:cl
        #:rove)
  (:local-nicknames
   (#:rules #:mallet/rules)
   (#:parser #:mallet/parser)
   (#:violation #:mallet/violation)))
(in-package #:mallet/tests/rules/needless-let-star)

(deftest needless-let-star-keyword-symbol
  (testing "Keyword :let* in ecase clauses should not be flagged"
    (let* ((code "(ecase op
                    (:let* (do-something))
                    (:other (do-other)))")
           (forms (parser:parse-forms code #p"test.lisp"))
           (rule (make-instance 'rules:needless-let*-rule))
           (violations (rules:check-form rule (first forms) #p"test.lisp")))
      (ok (null violations))))

  (testing "Keyword :let* in case clauses should not be flagged"
    (let* ((code "(case op
                    (:let* (do-something))
                    (otherwise nil))")
           (forms (parser:parse-forms code #p"test.lisp"))
           (rule (make-instance 'rules:needless-let*-rule))
           (violations (rules:check-form rule (first forms) #p"test.lisp")))
      (ok (null violations)))))

(deftest needless-let-star-valid
  (testing "Let* with sequential dependency is allowed"
    (let* ((code "(let* ((x 1)
                        (y (+ x 1)))
                     (list x y))")
           (forms (parser:parse-forms code #p"test.lisp"))
           (rule (make-instance 'rules:needless-let*-rule))
           (violations (rules:check-form rule (first forms) #p"test.lisp")))
      (ok (null violations))))

  (testing "Self-shadowing binding counts as dependency"
    (let* ((code "(let* ((x 1)
                        (x (+ x 1)))
                     x)")
           (forms (parser:parse-forms code #p"test.lisp"))
           (rule (make-instance 'rules:needless-let*-rule))
           (violations (rules:check-form rule (first forms) #p"test.lisp")))
      (ok (null violations))))

  (testing "Dependency via list constructor is recognized"
    (let* ((code "(let* ((var (first spec))
                        (bindings (list (list var))))
                   bindings)")
           (forms (parser:parse-forms code #p"test.lisp"))
           (rule (make-instance 'rules:needless-let*-rule))
           (violations (rules:check-form rule (first forms) #p"test.lisp")))
      (ok (null violations))))

  (testing "Dependency in nested function call is recognized"
    (let* ((code "(let* ((x (foo))
                        (y (bar x)))
                   y)")
           (forms (parser:parse-forms code #p"test.lisp"))
           (rule (make-instance 'rules:needless-let*-rule))
           (violations (rules:check-form rule (first forms) #p"test.lisp")))
      (ok (null violations))))

  (testing "Empty binding list is ignored"
    (let* ((code "(let* ()
                     (do-something))")
           (forms (parser:parse-forms code #p"test.lisp"))
           (rule (make-instance 'rules:needless-let*-rule))
           (violations (rules:check-form rule (first forms) #p"test.lisp")))
      (ok (null violations)))))

(deftest needless-let-star-invalid
  (testing "Single binding let* should be reported"
    (let* ((code "(let* ((x 1))
                     x)")
           (forms (parser:parse-forms code #p"test.lisp"))
           (rule (make-instance 'rules:needless-let*-rule))
           (violations (rules:check-form rule (first forms) #p"test.lisp")))
      (ok (= (length violations) 1))
      (ok (eq (violation:violation-rule (first violations)) :needless-let*))
      (ok (eq (violation:violation-severity (first violations)) :warning))
      (ok (search "Use 'let' instead of 'let*'" (violation:violation-message (first violations))))))

  (testing "Independent let* bindings should be reported"
    (let* ((code "(let* ((x (foo))
                        (y (bar)))
                     (list x y))")
           (forms (parser:parse-forms code #p"test.lisp"))
           (rule (make-instance 'rules:needless-let*-rule))
           (violations (rules:check-form rule (first forms) #p"test.lisp")))
      (ok (= (length violations) 1))
      (ok (eq (violation:violation-rule (first violations)) :needless-let*))))

  (testing "Bindings that only read outer scope should be reported"
    (let* ((code "(let ((a 1))
                     (let* ((x (+ a 1))
                            (y (+ a 2)))
                       (list x y)))")
           (forms (parser:parse-forms code #p"test.lisp"))
           (rule (make-instance 'rules:needless-let*-rule))
           (violations (rules:check-form rule (first forms) #p"test.lisp")))
      (ok (= (length violations) 1))
      (ok (eq (violation:violation-rule (first violations)) :needless-let*)))))

(defun check-code (code)
  "Return needless-let* violations for the forms of CODE."
  (let ((rule (make-instance 'rules:needless-let*-rule)))
    (mapcan (lambda (form) (rules:check-form rule form #p"test.lisp"))
            (parser:parse-forms code #p"test.lisp"))))

(deftest needless-let-star-special-variables
  (testing "Binding of an *earmuffed* variable read by a later call is a dependency"
    (ok (null (check-code "(defun run (options)
                             (let* ((*options* options)
                                    (ai (option \"ai\")))
                               ai))"))))

  (testing "Binding of a locally declared special variable is a dependency"
    (ok (null (check-code "(defun run (options)
                             (let* ((opts options)
                                    (ai (option \"ai\")))
                               (declare (special opts))
                               ai))"))))

  (testing "Special binding followed only by constant init forms is still needless"
    (let ((violations (check-code "(defun run (options)
                                     (let* ((*options* options)
                                            (n 1)
                                            (q 'sym))
                                       (list n q)))")))
      (ok (= 1 (length violations)))))

  (testing "Special binding after the calls does not create a dependency"
    (let ((violations (check-code "(defun run (options)
                                     (let* ((ai (option \"ai\"))
                                            (*options* options))
                                       ai))")))
      (ok (= 1 (length violations))))))

(deftest needless-let-star-file-special-names
  (testing "Variables proclaimed special in the file are collected"
    (let ((names (mallet/rules/forms/variables::collect-special-names
                  (mapcar #'parser:form-expr
                          (parser:parse-forms
                           "(defvar options nil)
                            (defparameter *p* 1)
                            (eval-when (:compile-toplevel) (declaim (special host)))
                            (defun f () (defvar not-toplevel))"
                           #p"test.lisp")))))
      (ok (member "options" names :test #'string-equal))
      (ok (member "*p*" names :test #'string-equal))
      (ok (member "host" names :test #'string-equal))
      (ok (not (member "not-toplevel" names :test #'string-equal))))))
