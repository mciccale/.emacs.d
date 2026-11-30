;;; `my-functions.el' --- My own functions  -*- lexical-binding: t; -*-

;; * Pwd management
(defun my/get-pwd (&rest keys)
  "Decrypt a password"
  (let ((result (apply #'auth-source-search keys)))
    (if result
        (funcall (plist-get (car result) :secret))
      nil)))

;; * Shell bootstrapping
(defun my/bootstrap-shell-path ()
  "Bootstrap my shell's PATH into Emacs"
  (let* ((shell-path-string (string-trim
                            (shell-command-to-string
                             "$SHELL --login -i -c 'printf \"%s\" $PATH'")))
         (path-list (split-string shell-path-string path-separator t)))
    (setenv "PATH" (string-join path-list path-separator))
    (setq exec-path path-list)))

;; * Slides
(defvar presentation-mode-active nil
  "A variable to keep track wether presentation mode is active.")
(defvar saved-background-color nil
  "Current background color.")

(defun my/slides-presentation ()
  "Sets presentation mode for the current buffer, in case that it's a
pdf-view-mode buffer"
  (interactive)
  (if (and (only-one-buffer-in-frame-p) (eq major-mode 'pdf-view-mode))
      (toggle-presentation-mode-setup)
    (message "Not in a single buffer with pdf-view-mode!")))

(defun only-one-buffer-in-frame-p ()
  "Return t if there is only one buffer displayed in the current frame, nil
otherwise."
  (let ((buffers (mapcar #'window-buffer (window-list))))
    (eq (length (delete-dups buffers)) 1)))

(defun toggle-background-color ()
  (if saved-background-color
      (progn
        (set-face-background 'default saved-background-color)
        (setq saved-background-color nil))
    (progn
      (setq saved-background-color (face-attribute 'default :background))
      (set-face-background 'default "black"))))

(defun toggle-presentation-mode-setup ()
  "Toggles presentation mode: Disable mode-line and evil-mode"
  (if presentation-mode-active
      (progn
        (setq mode-line-format t)
        (doom-modeline-mode)
        (evil-normal-state))
    (progn
      (doom-modeline-mode)
      (setq mode-line-format nil)
      (evil-emacs-state)))
  (toggle-background-color)
  (execute-kbd-macro (kbd "<f11>"))
  (setq presentation-mode-active (not presentation-mode-active)))

;; * Meetings
(defun my/meeting-close ()
  "Move the items under * Next meeting to a new dated heading in * Past meetings."
  (interactive)
  (with-current-buffer (find-file-noselect my/meetings)
    (org-with-wide-buffer
     (let ((next (org-find-exact-headline-in-buffer "Next meeting"))
           (past (org-find-exact-headline-in-buffer "Past meetings"))
           items)
       (unless (and next past)
         (user-error "Missing \"Next meeting\" or \"Past meetings\" heading"))
       (goto-char next)
       (when (org-goto-first-child)
         (let ((beg (point))
               (end (save-excursion (goto-char next) (org-end-of-subtree t t) (point))))
           (setq items (buffer-substring beg end))
           (delete-region beg end)))
       (unless items (user-error "Nothing to file under \"Next meeting\""))
       (goto-char past)
       (unless (org-goto-first-child)
         (org-end-of-subtree t t))
       (unless (bolp) (insert "\n"))
       (insert "** " (format-time-string "[%Y-%m-%d %a]") "\n"
               ;; demote the items one level, under the dated heading
               (replace-regexp-in-string "^\\(\\*+\\) " "*\\1 " items))
       (save-buffer)))))

;; Provide ourselves
(provide 'my-functions)

;;; `my-functions.el' ends here
