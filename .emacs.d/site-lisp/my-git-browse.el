;;; my-git-browse.el --- my git-browse wrappers -*- lexical-binding: t -*-

;;; Commentary:

;;; Code:

(defgroup my-git-browse nil
  "My git-browse wrappers."
  :prefix "my-git-browse-")

(defconst my-git-browse-git-browse-buffer-name "*git-browse*"
  "Buffer to git browse output.")

(defun my-git-browse--git-browse ()
  "Open the current file committed to git in browser.
Requires https://github.com/berquerant/gbrowse"
  (let ((file (buffer-file-name)))
    (unless file
      (user-error "Buffer is not visiting a file"))
    (let* ((path (file-name-nondirectory file))
           (linum (line-number-at-pos))
           (location (format "%s:%s" path linum)))
      (make-process
       :name "git-browse"
       :buffer my-git-browse-git-browse-buffer-name
       :command (list "gbrowse" location)
       :connection-type 'pipe))))

;;;###autoload
(defun my-git-browse-git-browse ()
  "Open the current file committed to git in browser.
Requires https://github.com/berquerant/gbrowse"
  (interactive)
  (my-git-browse--git-browse))

(provide 'my-git-browse)
;;; my-git-browse.el ends here
