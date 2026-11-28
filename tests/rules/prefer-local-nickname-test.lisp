(defpackage #:mallet/tests/rules/prefer-local-nickname
  (:use #:cl
        #:rove)
  (:local-nicknames
   (#:rules #:mallet/rules)
   (#:parser #:mallet/parser)
   (#:violation #:mallet/violation)))
(in-package #:mallet/tests/rules/prefer-local-nickname)

(defparameter *package-form* "(defpackage #:my-app/main (:use #:cl))
(in-package #:my-app/main)
")

(defun check-nickname (code &rest options)
  "Check CODE for prefer-local-nickname violations with a rule made with OPTIONS."
  (let ((tokens (parser:tokenize code #p"test.lisp"))
        (rule (apply #'make-instance 'rules:prefer-local-nickname-rule options)))
    (rules:check-tokens rule tokens #p"test.lisp")))

(defun in-package-file (code)
  "CODE after a defpackage and in-package."
  (concatenate 'string *package-form* code))

(deftest prefer-local-nickname-valid
  (testing "A short package name is fine"
    (ok (null (check-nickname (in-package-file "(foo:bar baz)")))))

  (testing "A local nickname is fine"
    (ok (null (check-nickname (in-package-file "(string:starts-with \"a\" x)")))))

  (testing "Package names inside the defpackage are fine"
    (ok (null (check-nickname "(defpackage #:my-app/main
  (:use #:cl)
  (:import-from #:my-app/utils/string #:starts-with)
  (:local-nicknames (#:string #:my-app/utils/string)))
(in-package #:my-app/main)
(starts-with \"a\" x)"))))

  (testing "Keywords and uninterned symbols with a slash are fine"
    (ok (null (check-nickname (in-package-file "(list :my-app/main #:my-app/main)")))))

  (testing "A qualified name in a string or a comment is fine"
    (ok (null (check-nickname (in-package-file "(print \"my-app/utils:x\") ; my-app/utils:y")))))

  (testing "A file without a defpackage is not checked"
    (ok (null (check-nickname "(my-app/build:build-all)"))))

  (testing "A package that does not match :packages is fine"
    (ok (null (check-nickname (in-package-file "(other/lib:f)") :packages '("my-app/"))))))

(deftest prefer-local-nickname-invalid
  (testing "A symbol qualified with a hierarchical package name is flagged"
    (let ((violations (check-nickname (in-package-file "(my-app/utils/string:starts-with \"a\" x)"))))
      (ok (= (length violations) 1))
      (ok (eq (violation:violation-rule (first violations)) :prefer-local-nickname))
      (ok (eq (violation:violation-severity (first violations)) :warning))
      (ok (= (violation:violation-line (first violations)) 3))
      (ok (search "my-app/utils/string:starts-with" (violation:violation-message (first violations))))))

  (testing "Double-colon access and function names are flagged"
    (ok (= 2 (length (check-nickname (in-package-file "(mapcar #'my-app/a:f (my-app/b::g))"))))))

  (testing "uiop:define-package also makes the file checked"
    (ok (= 1 (length (check-nickname "(uiop:define-package #:my-app/main (:use #:cl))
(in-package #:my-app/main)
(my-app/utils:f)")))))

  (testing ":packages selects the package names by prefix, without case"
    (let ((code (in-package-file "(MY-APP/utils:f) (other/lib:g) (short:h)")))
      (ok (= 1 (length (check-nickname code :packages '("my-app/")))))
      (ok (= 1 (length (check-nickname code :packages "my-app/"))))
      (ok (= 2 (length (check-nickname code :packages '("my-app/" "short"))))))))
