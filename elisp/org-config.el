;;; org-config.el --- Org-mode configuration  -*- lexical-binding: t; -*-

;; PhD related
(defconst my/phd "~/clip/Papers/MarcoCiccale_PhD/")
(defconst my/work      (concat my/phd "work.org"))
(defconst my/meetings  (concat my/phd "meetings.org"))
(defconst my/reading   (concat my/phd "reading.org"))
(defconst my/deadlines (concat my/phd "deadlines.org"))
(defconst my/studies   (concat my/phd "studies/"))
(defconst my/archive   (concat my/phd "archive/agenda-2026.org"))

;; Others
(defconst my/org "~/org/")
(defconst my/interests (concat my/org "interests.org"))

;; Agenda files (defined before use-package, which may run :config at once)
(defun my/update-agenda-files ()
  "Index, meetings, reading, deadlines, frozen agenda and study summaries."
  (setq org-agenda-files
        (append (list my/work my/meetings my/reading my/deadlines my/archive)
                (directory-files-recursively
                 (expand-file-name my/studies) "\\`summary\\.org\\'"))))

;; Org-mode
(use-package org
  :ensure nil
  :defer t
  :bind
  (("C-c c" . org-capture)
   ("C-c a" . org-agenda))
  :config
  (my/update-agenda-files)
  (advice-add 'org-agenda :before (lambda (&rest _) (my/update-agenda-files)))
  (setq org-return-follows-link t)
  (setq org-mime-export-options '(:with-toc nil))
  (setq org-capture-templates
        `(("s" "Study (clocks in; refile under its line)" entry
           (file+headline ,my/work "Inbox")
           "* ACTIVE %^{Title} :study:\n:PROPERTIES:\n:ID:       %(org-id-new)\n:SLUG:     %^{Slug}\n:CREATED:  %U\n:END:\n%?"
           :clock-in t :clock-keep t)
          ("n" "Note to the clocked task" item (clock) "%U %?")
          ("r" "Research line (idea)" entry (file+headline ,my/work "Lines")
           "* IDEA %^{Idea} :line:\n:PROPERTIES:\n:ID:       %(org-id-new)\n:SLUG:     %^{Slug}\n:CREATED:  %U\n:END:\n%?"
           :empty-lines 1)
          ("p" "Paper to read" entry (file+headline ,my/reading "Papers")
           "* TOREAD %^{Title}\n:PROPERTIES:\n:BIBKEY:   %^{BibTeX key}\n:END:\nURL: %^{URL}\n%?")
          ("i" "Interest (CS / music / movie / book)" entry (file ,my/interests)
         "* %^{Category|COMPSCI|MUSIC|MOVIES|BOOK} %^{Title}\n:PROPERTIES:\n:CREATED: %U\n:END:\n%^{Description}\n%?"
         :empty-lines 1)
		  ("m" "Meeting item" entry (file+headline ,my/meetings "Next meeting")
		   "* %?\n%a")))
 (setq org-agenda-custom-commands
        `(("R" "Research lines" tags-todo "line"
           ((org-agenda-files (list ,my/work))
            (org-agenda-sorting-strategy '(todo-state-up))))
          ("S" "Active studies" tags-todo "study/ACTIVE|WAITING"
           ((org-agenda-files (list ,my/work))))))
 (setq org-refile-targets
       `((,my/work    :maxlevel . 3)
         (,my/reading :maxlevel . 1)
         (nil :maxlevel . 3))
       org-refile-use-outline-path 'file
       org-outline-path-complete-in-steps nil)
  :hook
  (org-mode . my/org-mode-setup)
  (org-mode . org-indent-mode)
  (org-mode . visual-line-mode)
  (org-capture-mode . delete-other-windows))

;; Clocking and IDs
(with-eval-after-load 'org
  (require 'org-id)
  (require 'org-clock)
  (setq org-id-link-to-org-use-id 'create-if-interactive
        org-clock-persist 'history
        org-clock-in-resume t
        org-clock-idle-time 15
        org-log-note-clock-out t)
  (org-clock-persistence-insinuate))

;; Helper functions
(defun my/org-mode-setup ()
  (org-indent-mode)
  (variable-pitch-mode 0)
  (auto-fill-mode 0)
  (visual-line-mode 1)
  (setq evil-auto-indent nil))

;; Additional packages
(use-package org-mime
  :ensure t
  :straight t
  :after org)

(use-package org-bullets
  :ensure t
  :straight t
  :after org
  :hook
  (org-mode . org-bullets-mode))

;; Provide ourselves
(provide 'org-config)

;;; org-config.el ends here
