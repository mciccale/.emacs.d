;;; `early-init.el' --- Configurations before init.el  -*- lexical-binding: t; -*-

(when (eq system-type 'darwin)
  (setq mac-command-modifier 'meta)
  (setq mac-option-modifier 'none)
  (add-to-list 'default-frame-alist '(undecorated-round . t)))

;;; `early-init.el' ends here
