(defpackage #:mallet/tests/project-rules
  (:use #:cl #:rove)
  (:local-nicknames
   (#:config #:mallet/config)
   (#:engine #:mallet/engine)
   (#:errors #:mallet/errors)
   (#:rules #:mallet/rules)
   (#:violation #:mallet/violation)))
(in-package #:mallet/tests/project-rules)

(defclass sample-project-rule (rules:rule)
  ()
  (:default-initargs
   :name :sample-project-rule
   :description "Sample project rule"
   :severity :warning
   :category :practice
   :type :token))

(defclass built-in-name-rule (rules:rule)
  ()
  (:default-initargs
   :name :no-eval
   :description "Reuses a built-in rule name"
   :severity :warning
   :type :token))

(defclass alias-name-rule (rules:rule)
  ()
  (:default-initargs
   :name :if-without-else
   :description "Reuses a deprecated alias of a built-in rule"
   :severity :warning
   :type :token))

(defclass not-a-rule () ())

(defmacro with-isolated-registry (&body body)
  "Run BODY with an empty project rule registry, so loaded rules do not leak into other tests."
  `(let ((rules:*project-rules* (make-hash-table :test 'eq)))
     ,@body))

(defun fixture-path (name)
  (asdf:system-relative-pathname "mallet" (format nil "tests/fixtures/project-rules/~A" name)))

(defun parse-failure-cause (thunk)
  "Call THUNK and return the cause of the config-parse-failed it signals, or NIL."
  (handler-case (progn (funcall thunk) nil)
    (errors:config-parse-failed (e)
      (errors:config-parse-failed-cause e))))

(defmacro with-config-file ((path content) &body body)
  `(uiop:with-temporary-file (:stream out :pathname ,path :direction :output
                              :prefix "mallet-config" :type "lisp")
     (write-string ,content out)
     (force-output out)
     ,@body))

(deftest register-rule
  (testing "a registered rule can be created by name"
    (with-isolated-registry
      (ok (eq :sample-project-rule (rules:register-rule 'sample-project-rule)))
      (ok (typep (rules:make-rule :sample-project-rule) 'sample-project-rule))
      (ok (eq :error (rules:rule-severity
                      (rules:make-rule :sample-project-rule :severity :error))))))

  (testing "a rule is unknown until it is registered"
    (with-isolated-registry
      (ok (signals (rules:make-rule :sample-project-rule) 'error))))

  (testing "a built-in rule name cannot be reused"
    (with-isolated-registry
      (ok (signals (rules:register-rule 'built-in-name-rule) 'errors:invalid-project-rule))))

  (testing "a deprecated alias of a built-in rule cannot be reused"
    (with-isolated-registry
      (ok (signals (rules:register-rule 'alias-name-rule) 'errors:invalid-project-rule))))

  (testing "only subclasses of rule can be registered"
    (with-isolated-registry
      (ok (signals (rules:register-rule 'not-a-rule) 'errors:invalid-project-rule)))))

(deftest load-rules-directive
  (testing ":load-rules loads a rule file relative to the config file and the rule runs"
    (with-isolated-registry
      (let* ((cfg (config:load-config (fixture-path ".mallet.lisp")))
             (violations (engine:lint-file (fixture-path "target.lisp") :config cfg)))
        (ok (equal '(:no-legacy-prefix) (mapcar #'rules:rule-name (config:config-rules cfg))))
        (ok (equal '(6 9) (mapcar #'violation:violation-line violations))
            "comments, strings, other packages and suppressed forms are not reported")
        (ok (every (lambda (v) (eq :no-legacy-prefix (violation:violation-rule v)))
                   violations)))))

  (testing "a missing rule file is reported as a config error naming the file"
    (with-isolated-registry
      (with-config-file (path "(:mallet-config (:load-rules \"no-such-rules.lisp\"))")
        (let ((cause (parse-failure-cause (lambda () (config:load-config path)))))
          (ok (search "no-such-rules.lisp" cause))))))

  (testing "an error raised while loading a rule file is reported as a config error naming the file"
    (with-isolated-registry
      (uiop:with-temporary-file (:stream rules-out :pathname rules-path :direction :output
                                 :prefix "mallet-rules" :type "lisp")
        (write-string "(error \"boom from rule file\")" rules-out)
        (force-output rules-out)
        (with-config-file (path (format nil "(:mallet-config (:load-rules ~S))"
                                        (namestring rules-path)))
          (let ((cause (parse-failure-cause (lambda () (config:load-config path)))))
            (ok (search (namestring rules-path) cause))
            (ok (search "boom from rule file" cause)))))))

  (testing ":load-rules rejects non-string paths"
    (ok (signals (config:parse-config '(:mallet-config (:load-rules :foo))) 'error)))

  (testing "a preset can enable a rule loaded by :load-rules"
    (with-isolated-registry
      (with-config-file (path (format nil "(:mallet-preset :project (:extends :none) (:enable :no-legacy-prefix))~%~
                                           (:mallet-config (:extends :project) (:load-rules ~S))"
                                      (namestring (fixture-path "rules/no-legacy-prefix.lisp"))))
        (let ((cfg (config:load-config path)))
          (ok (equal '(:no-legacy-prefix)
                     (mapcar #'rules:rule-name (config:config-rules cfg)))))))))
