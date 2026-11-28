(defpackage #:mallet/tests/engine-rule-error
  (:use #:cl
        #:rove)
  (:local-nicknames
   (#:engine #:mallet/engine)
   (#:config #:mallet/config)
   (#:parser #:mallet/parser)
   (#:rules #:mallet/rules)
   (#:violation #:mallet/violation)))
(in-package #:mallet/tests/engine-rule-error)

;;; A rule that fails on one form must not end the whole run: the failure is
;;; reported as a :rule-error violation for that form, and the other forms and
;;; rules are still checked.

(define-condition simulated-rule-failure (error)
  ()
  (:report "simulated rule failure")
  (:documentation "Signaled by FAILING-RULE to simulate a bug in a rule."))

(defclass failing-rule (rules:rule)
  ()
  (:default-initargs
   :name :failing-test-rule
   :description "Signals an error on forms headed by BOOM"
   :severity :warning
   :category :suspicious
   :type :form))

(defmethod rules:check-form ((rule failing-rule) form file)
  (declare (ignore file))
  (let ((expr (parser:form-expr form)))
    (when (and (consp expr)
               (stringp (first expr))
               (string-equal (rules:symbol-name-from-string (first expr)) "boom"))
      (error 'simulated-rule-failure))
    '()))

(defun lint-string (code rules)
  "Write CODE to a temp file and lint it with RULES (rule instances)."
  (let ((path (uiop:tmpize-pathname
               (merge-pathnames "mallet-test-XXXXXXXX.lisp"
                                (uiop:temporary-directory)))))
    (unwind-protect
         (progn
           (uiop:with-output-file (s path :if-exists :supersede)
             (write-string code s))
           (engine:lint-file path :config (config:make-config :rules rules)))
      (uiop:delete-file-if-exists path))))

(deftest rule-error-is-reported-per-form
  (testing "a failing rule yields a :rule-error violation and the run continues"
    (let* ((violations (lint-string (format nil "(boom)~%(if a b)~%")
                                    (list (make-instance 'failing-rule)
                                          (rules:make-rule :missing-else))))
           (errors (remove :rule-error violations
                           :key #'violation:violation-rule :test-not #'eq))
           (else (remove :missing-else violations
                         :key #'violation:violation-rule :test-not #'eq)))
      (ok (= 1 (length errors)))
      (ok (= 1 (violation:violation-line (first errors))))
      (ok (search "failing-test-rule" (violation:violation-message (first errors))))
      (ok (= 1 (length else)) "other forms are still checked")
      (ok (= 2 (violation:violation-line (first else)))))))
