;;; Clean examples for unused-variables: variables used through local macros
;;; and through nested backquotes

;; BASE is read by the expansion of WITH-BASE, a local macro defined outside
;; the binding of BASE
(defun chain (node)
  (macrolet ((with-base (&body body)
               `(lambda (env) (let ((v (funcall base env))) ,@body v))))
    (let ((base (lambda (env) env)))
      (with-base (print node)))))

;; ,',DATA and ,',POS are evaluated when BYTES-REF is expanded
(defmacro bytes-ref (data pos)
  `(macrolet ((b (i) `(aref ,',data (+ ,',pos ,i))))
     (b 0)))
