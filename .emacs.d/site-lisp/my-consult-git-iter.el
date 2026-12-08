;;; my-consult-git-iter.el --- git-iter get interface using consult -*- lexical-binding: t; -*-

;;; Commentary:

;; Provides a Consult interface for local repositories discovered via `git-iter get'.
;; Replaces `consult-ghq' without requiring `ghq'.

;;; Code:

(require 'consult)

(defgroup my-consult-git-iter nil
  "Interface for `git-iter get' using consult."
  :prefix "my-consult-git-iter-"
  :group 'consult)

(defcustom my-consult-git-iter-command "git-iter"
  "Executable name or path for `git-iter'."
  :type 'string
  :group 'my-consult-git-iter)

(defcustom my-consult-git-iter-repos-root
  (or (getenv "GIT_ITER_REPOS_ROOT")
      (expand-file-name "~/src"))
  "Root directory passed to `git-iter -r'.
When nil or empty, `git-iter' relies on the GIT_ITER_REPOS_ROOT environment variable."
  :type '(choice (const :tag "Use GIT_ITER_REPOS_ROOT env var" nil)
                 directory)
  :group 'my-consult-git-iter)

(defcustom my-consult-git-iter-find-function
  (if (fboundp 'affe-find)
      #'affe-find
    #'consult-find)
  "Find function invoked after selecting a repository."
  :type 'function
  :group 'my-consult-git-iter)

(defcustom my-consult-git-iter-grep-function
  (if (fboundp 'affe-grep)
      #'affe-grep
    #'consult-grep)
  "Grep function invoked after selecting a repository."
  :type 'function
  :group 'my-consult-git-iter)

(defcustom my-consult-git-iter-switch-project-function
  #'project-switch-project
  "Switch project function invoked after selecting a repository."
  :type 'function
  :group 'my-consult-git-iter)

(defun my-consult-git-iter--args ()
  "Build argument list for `git-iter get'."
  (if (and my-consult-git-iter-repos-root
           (not (string-empty-p my-consult-git-iter-repos-root)))
      (list "-r" (expand-file-name my-consult-git-iter-repos-root) "get")
    (list "get")))

(defun my-consult-git-iter--list-candidates ()
  "Return local repository paths listed by `git-iter get'."
  (with-temp-buffer
    (let ((exit-code (apply #'call-process
                            my-consult-git-iter-command nil '(t nil) nil
                            (my-consult-git-iter--args))))
      (unless (zerop exit-code)
        (error "Failed to list repositories via %s (exit code %s)"
               my-consult-git-iter-command exit-code))
      (let (paths)
        (goto-char (point-min))
        (while (not (eobp))
          (let ((line (buffer-substring-no-properties
                       (line-beginning-position) (line-end-position))))
            (unless (string-empty-p line)
              (push line paths)))
          (forward-line 1))
        (nreverse paths)))))

;;;###autoload
(defun my-consult-git-iter-find ()
  "Find file from a repository selected via `git-iter get'."
  (interactive)
  (let* ((repo (consult--read (my-consult-git-iter--list-candidates)
                              :prompt "Repo: "
                              :require-match t))
         (default-directory repo))
    (funcall my-consult-git-iter-find-function repo)))

;;;###autoload
(defun my-consult-git-iter-grep ()
  "Grep inside a repository selected via `git-iter get'."
  (interactive)
  (let* ((repo (consult--read (my-consult-git-iter--list-candidates)
                              :prompt "Repo: "
                              :require-match t))
         (default-directory repo))
    (funcall my-consult-git-iter-grep-function repo)))

;;;###autoload
(defun my-consult-git-iter-switch-project ()
  "Switch project to a repository selected via `git-iter get'."
  (interactive)
  (let ((repo (consult--read (my-consult-git-iter--list-candidates)
                             :prompt "Repo: "
                             :require-match t)))
    (funcall my-consult-git-iter-switch-project-function repo)))

(provide 'my-consult-git-iter)
;;; my-consult-git-iter.el ends here
