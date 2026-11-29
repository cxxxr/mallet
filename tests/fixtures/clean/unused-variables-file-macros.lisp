;;; Clean examples for unused-variables: variables used through the template
;;; of a global macro defined in the same file

;; DEF-STRING-METHOD expands into code that reads the variable PROTO of the
;; place where it is used
(defmacro def-string-method (name (s &rest lambda-list) &body body)
  `(define-method proto ,name (this ,@lambda-list)
     (let ((,s (string this)))
       ,@body)))

(defun init-string-search (proto)
  (def-string-method "indexOf" (s search)
    (search search s)))
