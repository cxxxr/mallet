(defpackage #:mallet/utils
  (:use #:cl)
  (:export
   #:symbol-name-from-string
   #:keyword-string-p
   #:lambda-list-keyword-p
   #:form-head-matches-p
   #:proper-list-length
   #:proper-list-of-min-length-p
   #:proper-list-of-exact-length-p
   #:proper-list-of-length-range-p
   #:debug-mode-p
   #:backquote-operator
   #:some-evaluated-in-backquote
   #:*rule-aliases*
   #:resolve-rule-alias))
(in-package #:mallet/utils)

(defun symbol-name-from-string (str)
  "Extract the symbol name from a string representation.
Handles qualified symbols like \"PACKAGE:NAME\" → \"NAME\"
and unqualified symbols like \"NAME\" → \"NAME\".
Also handles Eclector reader objects gracefully."
  (cond
    ;; Normal string - extract symbol name
    ((stringp str)
     (let ((colon-pos (position #\: str :from-end t :test #'char=)))
       (if colon-pos
           (subseq str (1+ colon-pos))
           str)))
    ;; Eclector UNQUOTE object: (ECLECTOR.READER:UNQUOTE "string")
    ((and (consp str)
          (symbolp (first str))
          (or (eq (first str) 'eclector.reader:unquote)
              (and (eq (symbol-package (first str))
                       (find-package "ECLECTOR.READER"))
                   (string-equal (symbol-name (first str)) "UNQUOTE"))))
     ;; Recursively process the unquoted value
     (when (rest str)
       (symbol-name-from-string (second str))))
    ;; Other Eclector objects or unknown types - try to get a string representation
    ((consp str)
     (format nil "~A" (first str)))
    ;; Last resort - return as-is
    (t str)))

(defun keyword-string-p (str)
  "Check if STR is a keyword string (starts with colon)."
  (and (stringp str)
       (> (length str) 0)
       (char= (char str 0) #\:)))

(defun lambda-list-keyword-p (elem)
  "Check if ELEM is a lambda-list keyword (&optional, &key, etc.)."
  (and (stringp elem)
       (let ((name (symbol-name-from-string elem)))
         (and (> (length name) 0)
              (char= (char name 0) #\&)))))

(defun form-head-matches-p (head name)
  "Check if HEAD is a non-keyword string matching NAME (case-insensitive).
Useful for identifying special forms while excluding keyword arguments."
  (and (stringp head)
       (not (keyword-string-p head))
       (string-equal (symbol-name-from-string head) name)))

(defun proper-list-length (list)
  "Return the length of LIST if it is a proper list, or NIL otherwise.
This checks for proper list structure and calculates length in a single traversal,
unlike calling both PROPER-LIST-P and LENGTH separately."
  (when (listp list)
    (let ((length 0))
      (loop for tail = list then (cdr tail)
            while (consp tail)
            do (incf length)
            finally (return (if (null tail) length nil))))))

(defun proper-list-of-min-length-p (list min-length)
  "Check if LIST is a proper list with at least MIN-LENGTH elements.
Returns T if LIST is proper and has length >= MIN-LENGTH, NIL otherwise.
This combines proper-list-p and length checking in a single traversal for efficiency."
  (let ((len (proper-list-length list)))
    (and len (>= len min-length))))

(defun proper-list-of-exact-length-p (list length)
  "Check if LIST is a proper list with exactly LENGTH elements.
Returns T if LIST is proper and has length = LENGTH, NIL otherwise.
This combines proper-list-p and length checking in a single traversal for efficiency."
  (let ((len (proper-list-length list)))
    (and len (= len length))))

(defun proper-list-of-length-range-p (list min-length max-length)
  "Check if LIST is a proper list with length between MIN-LENGTH and MAX-LENGTH (inclusive).
Returns T if LIST is proper and has MIN-LENGTH <= length <= MAX-LENGTH, NIL otherwise.
This combines proper-list-p and length checking in a single traversal for efficiency."
  (let ((len (proper-list-length list)))
    (and len (>= len min-length) (<= len max-length))))

(defun debug-mode-p ()
  "Check if debug mode is enabled."
  (and (find-symbol "*DEBUG-MODE*" "MALLET")
       (symbol-value (find-symbol "*DEBUG-MODE*" "MALLET"))))

;;; Backquote templates

(defun backquote-operator (head)
  "Return :QUASIQUOTE, :UNQUOTE or :UNQUOTE-SPLICING when HEAD is the
corresponding Eclector reader symbol (the CAR of `x, ,x, ,@x or ,.x), else NIL."
  (when (and (symbolp head)
             (eq (symbol-package head) (find-package "ECLECTOR.READER")))
    (let ((name (symbol-name head)))
      (cond ((string= name "QUASIQUOTE") :quasiquote)
            ((string= name "UNQUOTE") :unquote)
            ((or (string= name "UNQUOTE-SPLICING")
                 (string= name "UNQUOTE-NSPLICING"))
             :unquote-splicing)
            (t nil)))))

(defun some-evaluated-in-backquote (predicate template)
  "Call PREDICATE on each form of the backquote TEMPLATE (the arguments of a
QUASIQUOTE form) that is evaluated when the backquote form is evaluated, and
return the first non-NIL value.

Unquote depth is counted through nested backquotes: each QUASIQUOTE adds a
level and each UNQUOTE removes one, and the argument of an unquote that
brings the depth to 0 is evaluated, whatever lies in between (a QUOTE
included).  So in `(f `(g ,',x ,y)) X is evaluated but Y is not: Y is
evaluated only when the inner backquote's expansion is.  The rest of the
template, data at this level, is not passed to PREDICATE.  Handles dotted
and circular templates."
  (let ((visited (make-hash-table :test 'eq)))
    (labels ((walk (x depth)
               (when (and (consp x) (not (gethash x visited)))
                 (setf (gethash x visited) t)
                 (let ((operator (backquote-operator (car x))))
                   (cond
                     ((and operator (consp (cdr x)))
                      (if (eq operator :quasiquote)
                          (walk (cadr x) (1+ depth))
                          (if (<= depth 1)
                              (funcall predicate (cadr x))
                              (walk (cadr x) (1- depth)))))
                     (t
                      (or (walk (car x) depth)
                          (walk (cdr x) depth))))))))
      (walk template 1))))

(defparameter *rule-aliases*
  '((:eval-usage          . :no-eval)
    (:ignore-errors-usage . :no-ignore-errors)
    (:allow-other-keys    . :no-allow-other-keys)
    (:if-without-else     . :missing-else)
    (:final-newline       . :missing-final-newline)
    (:interned-package-symbol . :defpackage-interned-symbol)
    (:error-with-string-only  . :error-without-custom-condition))
  "Deprecated rule name aliases mapping old-name to canonical new-name.")

(defun resolve-rule-alias (name)
  "Resolve NAME to its canonical form, emitting a deprecation warning if it is an alias.

   If NAME is a known deprecated alias, warns and returns the canonical name.
   Otherwise returns NAME unchanged."
  (let ((canonical (cdr (assoc name *rule-aliases*))))
    (when canonical
      (warn "Rule name ~S is deprecated; use ~S instead." name canonical))
    (or canonical name)))
