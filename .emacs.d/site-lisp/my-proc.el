;;; my-proc.el --- my process utilities -*- lexical-binding: t -*-

;;; Commentary:

;;; Code:

(require 'subr-x)

(defgroup my-proc nil
  "My process utilities."
  :prefix "my-proc-")

(defun my-proc-shell-command-to-string-secure (&rest args)
  "Run ARGS directly without a shell and return trimmed stdout, or nil on error."
  (when args
    (with-temp-buffer
      (let ((status (apply #'call-process (car args) nil '(t nil) nil (cdr args))))
        (when (and (integerp status) (zerop status))
          (string-trim-right (buffer-string)))))))

(provide 'my-proc)
;;; my-proc.el ends here
