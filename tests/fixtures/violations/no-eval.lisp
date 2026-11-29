;;; Test file for no-eval rule

;; Bad: direct eval
(defun run-code (expr)
  (eval expr))

;; Bad: eval via funcall
(defun run-fn (expr)
  (funcall #'eval expr))

;; Bad: eval via apply
(defun run-apply (forms)
  (apply #'eval forms))

;; Good: no eval
(defun add (x y)
  (+ x y))

;; Good: EVAL from another package is not cl:eval (issue #14)
(defun run-js (code)
  (js:eval code))

;; Bad: explicitly qualified cl:eval
(defun run-cl (expr)
  (cl:eval expr))
