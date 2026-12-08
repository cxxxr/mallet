(defpackage #:mallet-fixture/no-legacy-prefix
  (:use #:cl)
  (:local-nicknames
   (#:base #:mallet/rules/base)
   (#:parser #:mallet/parser)
   (#:violation #:mallet/violation)
   (#:rules #:mallet/rules)))
(in-package #:mallet-fixture/no-legacy-prefix)

(defclass no-legacy-prefix-rule (base:rule)
  ()
  (:default-initargs
   :name :no-legacy-prefix
   :description "Import from the defining package instead of using the legacy: nickname"
   :severity :warning
   :category :practice
   :type :token))

(defun legacy-symbol-p (raw)
  (let ((colon (position #\: raw)))
    (and colon
         (string-equal "legacy" raw :end2 colon))))

(defmethod base:check-tokens ((rule no-legacy-prefix-rule) tokens file)
  (loop for token in tokens
        when (and (eq (parser:token-type token) :symbol)
                  (legacy-symbol-p (parser:token-raw token)))
          collect (make-instance 'violation:violation
                                 :rule :no-legacy-prefix
                                 :file file
                                 :line (parser:token-line token)
                                 :column (parser:token-column token)
                                 :severity (base:rule-severity rule)
                                 :message (format nil "Avoid the legacy: nickname: ~A"
                                                  (parser:token-raw token)))))

(rules:register-rule 'no-legacy-prefix-rule)
