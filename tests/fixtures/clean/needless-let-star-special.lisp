;;; Clean examples for needless-let*: bindings of special variables

(defvar *options* nil
  "Options of the command.")

(defun option (name)
  "Return the value of the option NAME."
  (cdr (assoc name *options* :test #'string=)))

;; OPTION reads the dynamic binding of *OPTIONS* established just before:
;; with LET, it would read the global value.
(defun run (options)
  "Return the AI option of OPTIONS."
  (let* ((*options* options)
         (ai (option "ai")))
    ai))
