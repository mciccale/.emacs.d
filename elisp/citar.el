;;; citar.el --- Bibliography configuration

(use-package citar
  :ensure t
  :straight t
  :custom
  (citar-bibliography '("~/clip/bibtex/clip/clip.bib"
                        "~/clip/bibtex/clip/general.bib")))
