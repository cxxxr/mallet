(defpackage #:mallet/rules/tokens/prefer-local-nickname
  (:use #:cl)
  (:local-nicknames
   (#:base #:mallet/rules/base)
   (#:parser #:mallet/parser)
   (#:violation #:mallet/violation))
  (:export #:prefer-local-nickname-rule))
(in-package #:mallet/rules/tokens/prefer-local-nickname)

(defclass prefer-local-nickname-rule (base:rule)
  ((packages
    :initarg :packages
    :initform nil
    :reader rule-packages
    :documentation "The package names to report, as prefixes compared without case:
a string or a list of strings (\"my-app/\" matches my-app/db and my-app/db/query).
When NIL (default), every package whose name contains a slash (a hierarchical name
such as my-app/db) is reported."))
  (:default-initargs
   :name :prefer-local-nickname
   :description "Refer to a package with a long name through a local nickname"
   :severity :warning
   :category :style
   :type :token)
  (:documentation "Rule to detect symbols qualified with a long package name, such as
my-app/utils/string:starts-with, in a file that defines a package.  The package's
defpackage can give it a local nickname instead, (:local-nicknames (#:string
#:my-app/utils/string)), and the code then reads string:starts-with.

Only files with a DEFPACKAGE or DEFINE-PACKAGE form are checked: a script without
one has no package to give the nickname to."))

(defun qualified-package-name (raw)
  "The package part of RAW when it is a package-qualified symbol (\"foo/bar:baz\"
and \"foo/bar::baz\" are qualified by \"foo/bar\"), else NIL.  Keywords, uninterned
symbols and the tokenizer's artifacts of escaped quotes (a trailing backslash) are
not qualified."
  (when (and (stringp raw)
             (plusp (length raw))
             (char/= (char raw (1- (length raw))) #\\))
    (let ((colon (position #\: raw)))
      (when (and colon (plusp colon) (char/= (char raw 0) #\#) (char/= (char raw 0) #\|))
        (subseq raw 0 colon)))))

(defun reported-package-p (rule name)
  "Whether RULE reports symbols qualified by the package NAME."
  (let ((packages (rule-packages rule)))
    (if packages
        (some (lambda (prefix)
                (let ((prefix (string prefix)))
                  (and (<= (length prefix) (length name))
                       (string-equal prefix name :end2 (length prefix)))))
              (if (listp packages) packages (list packages)))
        (find #\/ name))))

(defun defines-package-p (tokens)
  "Whether TOKENS have a DEFPACKAGE or DEFINE-PACKAGE form (UIOP:DEFINE-PACKAGE too)."
  (loop for (previous token) on (cons nil tokens)
        thereis (and token previous
                     (eq (parser:token-type previous) :open-paren)
                     (eq (parser:token-type token) :symbol)
                     (member (base:symbol-name-from-string (parser:token-raw token))
                             '("DEFPACKAGE" "DEFINE-PACKAGE")
                             :test #'string-equal))))

(defmethod base:check-tokens ((rule prefer-local-nickname-rule) tokens file)
  "Check TOKENS for symbols qualified with a long package name, in a file that
defines a package."
  (when (defines-package-p tokens)
    (loop for token in tokens
          for name = (and (eq (parser:token-type token) :symbol)
                          (qualified-package-name (parser:token-raw token)))
          when (and name (reported-package-p rule name))
            collect (make-instance 'violation:violation
                                   :rule :prefer-local-nickname
                                   :file file
                                   :line (parser:token-line token)
                                   :column (parser:token-column token)
                                   :severity (base:rule-severity rule)
                                   :message (format nil "Use a local nickname for ~A: ~A"
                                                    name (parser:token-raw token))
                                   :fix nil))))
