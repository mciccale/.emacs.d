;;; org-config.el --- Org-mode configuration  -*- lexical-binding: t; -*-

;; PhD related
(defconst my/phd "~/clip/Papers/MarcoCiccale_PhD/")
(defconst my/agenda (concat my/phd "agenda.org"))
(defconst my/meetings (concat my/phd "meetings.org"))
(defconst my/research (concat my/phd "research/research.org"))
(defconst my/reading  (concat my/phd "research/reading.org"))
(defconst my/ciao (concat my/phd "ciao/ciao.org"))

;; Others
(defconst my/org "~/org/")
(defconst my/interests (concat my/org "interests.org"))

;; Org-mode
(use-package org
  :ensure nil
  :defer t
  :bind
  (("C-c c" . org-capture)
   ("C-c a" . org-agenda))
  :config
  (setq org-agenda-files `(,my/agenda ,my/meetings ,my/research ,my/ciao))
  (setq org-return-follows-link t)
  (setq org-mime-export-options '(:with-toc nil))
  (setq org-capture-templates
        `(("r" "Research idea" entry (file ,my/research)
           "* IDEA %^{Idea}\n:PROPERTIES:\n:CREATED: %U\n:END:\n%?"
           :empty-lines 1)
          ("p" "Paper to read" entry (file+headline ,my/reading "Papers")
           "* TOREAD %^{Title}\nURL: %^{URL}\n%?")
          ("i" "Interest (CS / music / movie / book)" entry (file ,my/interests)
         "* %^{Category|COMPSCI|MUSIC|MOVIES|BOOK} %^{Title}\n:PROPERTIES:\n:CREATED: %U\n:END:\n%^{Description}\n%?"
         :empty-lines 1)
		  ("m" "Meeting item" entry (file+headline ,my/meetings "Next meeting")
		   "* %?\n%a")))
 (setq org-agenda-custom-commands
        `(("R" "Research lines" todo "ACTIVE|WRITING|IDEA"
           ((org-agenda-files (list ,my/research))
            (org-agenda-sorting-strategy '(todo-state-up))))))
 (setq org-refile-targets
       `((,my/research :maxlevel . 2)
         (,my/reading  :maxlevel . 1)
         (nil :maxlevel . 3))
       org-refile-use-outline-path 'file
       org-outline-path-complete-in-steps nil)
  :hook
  (org-mode . my/org-mode-setup)
  (org-mode . org-indent-mode)
  (org-mode . visual-line-mode)
  (org-capture-mode . delete-other-windows))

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
