;;; ciao-switch-version.el --- Switch among built Ciao trees -*- lexical-binding: t; -*-

;; Given a number of Ciao source trees (e.g., git worktrees), the idea
;; is not to install them (./ciao-boot.sh install) but rather just
;; build each of them (./ciao-boot.sh build) and then use these
;; commands to:
;;
;; M-x ciao-switch-version  -- make Emacs use the Ciao in a tree, as if
;;                             it were the installed one: environment
;;                             and Ciao mode (with flycheck-ciao and
;;                             company-ciao);
;;                          -- with a prefix argument, remove Ciao
;;                             from Emacs
;; M-x ciao-which-version   -- show which Ciao tree Emacs is using
;; M-x ciao-shell           -- start a shell that uses the Ciao in a tree
;; M-x ciao-clean-shell     -- start a shell without Ciao
;;
;; The last tree selected is saved in `ciao-version-file'. To select it
;; again at startup, put this in the init file, instead of the lines
;; that ./ciao-boot.sh install adds:
;;
;;   (load-library "ciao-switch-version")
;;   (add-hook 'after-init-hook #'ciao-switch-version-restore 90)
;;
;; (late, so that flycheck and company, if used, are already loaded).

(require 'seq)
(require 'subr-x)

;; Loaded when used
(defvar explicit-shell-file-name)
(defvar Info-directory-list)
(defvar Info-additional-directory-list)
(defvar Info-dir-contents)
(defvar Man-path)
(declare-function info-initialize "info")
(declare-function comint-send-string "comint")
;; From the Ciao mode being switched
(declare-function ciao-server-stop "ciao-server")
(declare-function flycheck-ciao-setup "flycheck-ciao")
(declare-function company-ciao-setup "company-ciao")

(defgroup ciao-version nil
  "Switching among built Ciao trees."
  :group 'tools)

(defcustom ciao-version-file
  ;; (locate-user-emacs-file "ciao-version")
  "~/.ciao.d/ciao-version"
  "File where `ciao-switch-version' saves the selected Ciao tree."
  :type 'file)

(defcustom ciao-version-mode-line t
  "Non-nil means show the selected Ciao tree in Ciao buffers' mode line."
  :type 'boolean)

;; * Ciao trees

(defun ciao-version--root (dir)
  (file-name-as-directory (expand-file-name dir)))

(defun ciao-version--name (root)
  "Return a short display name for ROOT."
  (if root
      (file-name-nondirectory (directory-file-name root))
    "none"))

(defun ciao-version--source-tree-p (dir)
  (file-exists-p (expand-file-name "ciao-boot.sh" dir)))

(defun ciao-version--env-program (root)
  (expand-file-name "build/bin/ciao-env" root))

(defvar ciao-version--clean-environment)

(defun ciao-version--emacs-dir (root)
  "The directory of the ciao_emacs bundle that the Ciao tree ROOT uses.
It is where ROOT's ciao command finds it (`ciao info --src'), which
may be a workspace shared by several trees; else (e.g., a tree older
than that option) ROOT's bndls/ciao_emacs."
  (or (let ((process-environment
             (copy-sequence ciao-version--clean-environment)))
        (with-temp-buffer
          (when (eq 0 (condition-case nil
                          (call-process (expand-file-name "build/bin/ciao" root)
                                        nil '(t nil) nil
                                        "info" "--src" "ciao_emacs")
                        (error nil)))
            (goto-char (point-min))
            (let ((dir (buffer-substring (point) (line-end-position))))
              (and (file-name-absolute-p dir)
                   (file-directory-p dir)
                   (file-name-as-directory dir))))))
      (expand-file-name "bndls/ciao_emacs/" root)))

(defun ciao-version--elisp-dir (root)
  (expand-file-name "elisp/" (ciao-version--emacs-dir root)))

(defun ciao-version--workspaces ()
  "The Ciao workspaces: those in CIAOPATH, or ~/.ciao if there are none."
  ;; nil: `parse-colon-path' of an empty entry
  (or (delq nil (parse-colon-path (getenv "CIAOPATH")))
      (list "~/.ciao")))

(defun ciao-version--ciao-dir-p (dir)
  "Non-nil if DIR is put in a search path by Ciao.
That is, the build/bin or build/doc of a Ciao source tree, or
something in a workspace (see `ciao-version--workspaces')."
  ;; nil: `parse-colon-path' of an empty PATH entry
  (and dir
       (not (string-empty-p dir))
       (let ((dir (directory-file-name (expand-file-name dir))))
         (or (seq-some (lambda (wksp)
                         (string-prefix-p (file-name-as-directory
                                           (expand-file-name wksp))
                                          (file-name-as-directory dir)))
                       (ciao-version--workspaces))
             (and (member (file-name-nondirectory dir) '("bin" "doc"))
                  (let ((build (directory-file-name
                                (file-name-directory dir))))
                    (and (equal (file-name-nondirectory build) "build")
                         (ciao-version--source-tree-p
                          (file-name-directory build)))))))))

(defun ciao-version--root-from-path ()
  "Return the Ciao tree whose build/bin comes first in PATH, if any."
  (seq-some (lambda (dir)
              (and (ciao-version--ciao-dir-p dir)
                   (let ((root (expand-file-name "../.." dir)))
                     (and (ciao-version--source-tree-p root)
                          (ciao-version--root root)))))
            (parse-colon-path (getenv "PATH"))))

(defvar ciao-version-current (ciao-version--root-from-path)
  "Root of the Ciao tree in Emacs's environment, or nil if none.")

(defun ciao-version--check-tree (root)
  "Signal an error unless ROOT is a built Ciao tree.
Return the Ciao mode sources newer than their compiled files."
  (let* ((elisp (ciao-version--elisp-dir root))
         (config (expand-file-name "ciao-config.el" elisp)))
    (unless (ciao-version--source-tree-p root)
      (user-error "Not a Ciao source tree: %s" root))
    (unless (file-executable-p (ciao-version--env-program root))
      (user-error "Ciao is not built in %s (no build/bin/ciao-env)" root))
    (dolist (file (list config (expand-file-name "ciao-site-file.el" elisp)))
      (unless (file-exists-p file)
        (user-error "The Ciao mode is not built (no %s)" file)))
    (seq-filter (lambda (el)
                  (let ((elc (concat el "c")))
                    (and (file-exists-p elc)
                         (file-newer-than-file-p el elc))))
                (directory-files elisp t "\\.el\\'"))))

(defun ciao-version--read-tree ()
  "Prompt for a Ciao tree, starting from the one containing
`default-directory', if any."
  (let ((dir "~/clip/Systems"))
	;; ((dir default-directory))
	(expand-file-name
	 (read-directory-name
      "Ciao tree: "
      (or (locate-dominating-file dir "build/bin/ciao-env") dir)
      nil t))))

;; * Environments

(defun ciao-version--environment-without-ciao ()
  "Return `process-environment' with Ciao-related entries removed.
CIAOPATH is kept."
  (let ((case-fold-search t))
    (delq nil
          (mapcar
           (lambda (entry)
             (let ((equals (string-search "=" entry)))
               (if (null equals)
                   entry
                 (let ((name (substring entry 0 equals))
                       (value (substring entry (1+ equals))))
                   (cond
                    ((string= (upcase name) "CIAOPATH") entry)
                    ;; CIAO, LPDOC and CIAOPP override the mode's binaries
                    ((or (string-match-p "ciao" name)
                         (string= (upcase name) "LPDOC"))
                     nil)
                    ((member name '("PATH" "MANPATH" "INFOPATH"))
                     (let ((dirs (seq-remove #'ciao-version--ciao-dir-p
                                             (split-string value path-separator))))
                       ;; Unset rather than empty: empty means default dirs
                       (unless (seq-every-p #'string-empty-p dirs)
                         (concat name "=" (string-join dirs path-separator)))))
                    (t entry))))))
           process-environment))))

(defvar ciao-version--clean-environment
  (ciao-version--environment-without-ciao)
  "Snapshot of the Emacs environment with Ciao references removed.")

(defun ciao-refresh-clean-environment ()
  "Recapture the current environment after removing Ciao settings."
  (interactive)
  (setq ciao-version--clean-environment
        (ciao-version--environment-without-ciao))
  (message "Ciao-free base environment refreshed"))

(defun ciao-version--environment-from-ciao-env (program)
  "Return the environment that results from running ciao-env PROGRAM."
  (let ((process-environment (copy-sequence ciao-version--clean-environment))
        (marker "__EMACS_CIAO_ENVIRONMENT__"))
    (with-temp-buffer
      (unless (eq 0 (call-process
                     "/bin/sh" nil t nil "-c"
                     (format "out=$(%s --sh) || exit 1\neval \"$out\"\necho %s\nexec /usr/bin/env"
                             (shell-quote-argument program) marker)))
        (error "Running %s failed:\n%s" program (buffer-string)))
      (goto-char (point-min))
      (unless (search-forward (concat marker "\n") nil t)
        (error "Could not obtain the environment set by %s" program))
      (split-string (buffer-substring-no-properties (point) (point-max))
                    "\n" t))))

(defun ciao-version--environment (root)
  "Return the environment for the Ciao tree ROOT, or without Ciao if nil.
Only the variables that ciao-env sets are taken from it, not those
that the shell running it sets."
  (let ((process-environment (copy-sequence ciao-version--clean-environment)))
    (when root
      (dolist (entry (ciao-version--environment-from-ciao-env
                      (ciao-version--env-program root)))
        (let ((equals (string-search "=" entry)))
          (unless (or (null equals)
                      (member entry ciao-version--clean-environment)
                      (member (substring entry 0 equals)
                              '("PWD" "OLDPWD" "SHLVL" "_")))
            (setenv (substring entry 0 equals)
                    (substring entry (1+ equals)))))))
    ;; Tells shell init files that Emacs selected the Ciao to use
    (setenv "EMACS_CIAO_WORKTREE" (or root "none"))
    process-environment))

;; * The Ciao mode

;; flycheck-ciao and company-ciao are in contrib/
(defconst ciao-version--mode-dir-regexp
  "/ciao_emacs/\\(?:elisp\\|contrib/\\(?:flycheck\\|company\\)-ciao\\)/"
  "Matches the directories of the Ciao mode files in the ciao_emacs
bundle, wherever it is (a Ciao tree or a workspace).")

(defun ciao-version--mode-file-p (file)
  (and (stringp file) (string-match-p ciao-version--mode-dir-regexp file)))

(defun ciao-version--loaded-mode-dirs ()
  "Return the ciao_emacs bundles that loaded Ciao mode files come from."
  (seq-uniq
   (seq-keep (lambda (entry)
               (let ((file (car entry)))
                 (and (ciao-version--mode-file-p file)
                      (substring file 0
                                 (+ (string-match ciao-version--mode-dir-regexp file)
                                    (length "/ciao_emacs/"))))))
             load-history)))

(defun ciao-version--buffers-in-mode (modes)
  (seq-filter (lambda (buffer) (memq (buffer-local-value 'major-mode buffer) modes))
              (buffer-list)))

(defun ciao-version--server-live-p ()
  (and (boundp 'ciao-server-process)
       (processp ciao-server-process)
       (process-live-p ciao-server-process)))

(defun ciao-version--stop-processes ()
  "Kill the Ciao top levels and server, after confirmation.
Their code is about to be unloaded. Signal an error if the user
does not confirm."
  (let ((buffers (seq-filter
                  (lambda (buffer)
                    (with-current-buffer buffer
                      (or (eq major-mode 'ciao-inferior-mode)
                          ;; A minor mode, in the CiaoPP Interface buffer
                          (bound-and-true-p ciaopp-gmenu-mode)
                          (and (boundp 'ciao-ciaopp-gmenu-buffer-name)
                               (equal (buffer-name) ciao-ciaopp-gmenu-buffer-name)))))
                  (buffer-list)))
        (server (ciao-version--server-live-p)))
    (when (or buffers server)
      (unless (yes-or-no-p
               (format "Kill %s? "
                       (string-join (append (mapcar #'buffer-name buffers)
                                            (and server '("the ciao-serve server")))
                                    ", ")))
        (user-error "Ciao version not switched"))
      (when server
        (ciao-server-stop))
      (dolist (buffer buffers)
        (let ((process (get-buffer-process buffer))
              (kill-buffer-query-functions nil))
          ;; Their sentinel and filter would run after being unloaded
          (when process
            (set-process-sentinel process #'ignore)
            (set-process-filter process #'ignore)
            (set-process-query-on-exit-flag process nil)
            (delete-process process))
          (kill-buffer buffer))))))

(defun ciao-version--unload-mode ()
  "Unload all Ciao mode files, from whichever trees they were loaded.
Return the buffers that were in Ciao mode, which unloading leaves in
Fundamental mode."
  (let ((buffers (ciao-version--buffers-in-mode '(ciao-mode))))
    (when (fboundp 'flycheck-stop)
      (dolist (buffer buffers)
        (with-current-buffer buffer
          (when (bound-and-true-p flycheck-mode)
            (flycheck-stop)))))
    ;; Not undone by `unload-feature' in trees older than
    ;; `ciao-help-unload-function'
    (advice-remove 'Info-try-follow-nearest-node 'ciao-info-follow-whole-url)
    (when (boundp 'company-backends)
      (setq company-backends
            (seq-remove (lambda (backend)
                          (eq (if (consp backend) (car backend) backend)
                              'company-ciao))
                        company-backends)))
    ;; Collected first: unloading changes `load-history'
    (dolist (feature (seq-keep (lambda (entry)
                                 (and (ciao-version--mode-file-p (car entry))
                                      (cdr (assq 'provide (cdr entry)))))
                               load-history))
      (when (featurep feature)
        (unload-feature feature t)))
    (setq load-path
          (seq-remove (lambda (dir)
                        (ciao-version--mode-file-p
                         (file-name-as-directory (expand-file-name dir))))
                      load-path))
    buffers))

(defun ciao-version--load-mode (root)
  "Load the Ciao mode of tree ROOT, as its installation would."
  (let ((contrib (expand-file-name "contrib/" (ciao-version--emacs-dir root))))
    ;; Before loading the mode: init files may load these after `ciao'
    (dolist (dir '("flycheck-ciao" "company-ciao"))
      (let ((dir (expand-file-name dir contrib)))
        (when (file-directory-p dir)
          (add-to-list 'load-path dir))))
    (load (expand-file-name "ciao-site-file.el" (ciao-version--elisp-dir root))
          nil t t)
    ;; The setup functions are global: we run them now, and also on
    ;; each activation as stated in their installation instructions
    (when (and (featurep 'flycheck) (locate-library "flycheck-ciao"))
      (require 'flycheck-ciao)
      (flycheck-ciao-setup)
      (add-hook 'flycheck-mode-hook #'flycheck-ciao-setup))
    (when (and (featurep 'company) (locate-library "company-ciao"))
      (require 'company-ciao)
      (company-ciao-setup)
      (add-hook 'company-mode-hook #'company-ciao-setup))
    ;; Also in INFOPATH
    (setq Info-directory-list (delete-dups Info-directory-list))))

(defun ciao-version--restore-buffers (buffers)
  "Put BUFFERS, which were in Ciao mode, back in their default mode.
Also put in Ciao mode the file buffers that it now fits, e.g.,
those visited while Emacs had no Ciao mode loaded."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (cond ((and buffer-file-name
                  (or (memq buffer buffers)
                      (and (fboundp 'ciao-mode)
                           (not (eq major-mode 'ciao-mode))
                           (eq (assoc-default buffer-file-name auto-mode-alist
                                              #'string-match)
                               'ciao-mode))))
             (normal-mode))
            ((memq buffer buffers)
             (when (fboundp 'ciao-mode) (ciao-mode)))))))

;; * Info, man, exec-path

(defun ciao-version--refresh-path ()
  "Synchronize `exec-path' with the current PATH."
  (setq exec-path (append (parse-colon-path (getenv "PATH"))
                          (list exec-directory))))

(defun ciao-version--refresh-info ()
  "Make Info use the current INFOPATH, dropping Ciao manuals added by the mode."
  (require 'info)
  (dolist (buffer (ciao-version--buffers-in-mode '(Info-mode)))
    (kill-buffer buffer))
  (setq Info-default-directory-list
        (seq-remove #'ciao-version--ciao-dir-p Info-default-directory-list))
  (setq Info-additional-directory-list
        (seq-remove #'ciao-version--ciao-dir-p Info-additional-directory-list))
  ;; Info reuses its dir node while the dir files do not change
  (setq Info-dir-contents nil)
  (setq Info-directory-list nil)
  (info-initialize))

(defun ciao-version--refresh-man ()
  "Make Man use the current MANPATH and discard formatted pages."
  (require 'man)
  (setq Man-path nil)
  (dolist (buffer (ciao-version--buffers-in-mode '(Man-mode)))
    (kill-buffer buffer)))

;; * ciao-switch-version, ciao-which-version

(defun ciao-version--save (root)
  (with-temp-file ciao-version-file
    (insert (or root "none") "\n")))

(defun ciao-version--warn-shells (root)
  "Warn about shells whose environment is for a tree other than ROOT."
  (let ((shells (seq-filter
                 (lambda (buffer)
                   (with-current-buffer buffer
                     (and (get-buffer-process buffer)
                          (not (memq ciao-version--shell-root '(pinned unknown)))
                          (not (equal ciao-version--shell-root root)))))
                 (ciao-version--buffers-in-mode '(shell-mode)))))
    (when shells
      (display-warning
       'ciao-version
       (format "These shells still use Ciao %s: %s"
               (string-join (seq-uniq (mapcar (lambda (buffer)
                                                (ciao-version--name
                                                 (buffer-local-value
                                                  'ciao-version--shell-root buffer)))
                                              shells))
                            ", ")
               (string-join (mapcar #'buffer-name shells) ", "))
       :warning))))

(defun ciao-switch-version (root)
  "Make Emacs use the built Ciao tree ROOT, as if it were installed.

Set PATH, MANPATH and INFOPATH as ROOT's ciao-env does, and replace
the loaded Ciao mode, flycheck-ciao and company-ciao by ROOT's.
Buffers in Ciao mode are put in the new mode. Running Ciao top
levels and the ciao-serve server must be killed; we ask first.
The choice is saved in `ciao-version-file', for
`ciao-switch-version-restore'.

With a prefix argument (ROOT nil), remove Ciao from Emacs: from the
environment, and unload the Ciao mode."
  (interactive
   (list (unless current-prefix-arg (ciao-version--read-tree))))
  (let* ((root (and root (ciao-version--root root)))
         (stale (and root (ciao-version--check-tree root)))
         (environment (ciao-version--environment root)))
    (ciao-version--stop-processes)
    (let ((buffers (ciao-version--unload-mode)))
      (setq process-environment environment)
      (setq ciao-version-current root)
      (ciao-version--refresh-path)
      (ciao-version--refresh-info)
      (ciao-version--refresh-man)
      (when root
        (ciao-version--load-mode root))
      (ciao-version--restore-buffers buffers))
    (ciao-version--save root)
    (when stale
      (display-warning
       'ciao-version
       (format "Ciao mode files newer than their .elc, which are loaded instead: %s\n\
Rebuild them with %sbuild/bin/ciao_builder build --bin ciao_emacs"
               (string-join (mapcar #'file-name-nondirectory stale) ", ")
               root)
       :warning))
    (ciao-version--warn-shells root)
    (message "Switched Emacs to use this Ciao version: %s" (ciao-version--name root))))

(defun ciao-switch-version-restore ()
  "Switch to the Ciao tree saved by the last `ciao-switch-version'.
Meant for init files: problems are reported as warnings."
  (when (file-readable-p ciao-version-file)
    (let ((saved (string-trim (with-temp-buffer
                                (insert-file-contents ciao-version-file)
                                (buffer-string)))))
      (condition-case err
          (ciao-switch-version (unless (equal saved "none") saved))
        (error
         (display-warning 'ciao-version
                          (format "Could not switch to Ciao %s: %s"
                                  saved (error-message-string err))))))))

(defun ciao-which-version ()
  "Show the Ciao tree Emacs uses, and where the Ciao mode comes from."
  (interactive)
  (let ((dirs (ciao-version--loaded-mode-dirs)))
    (message "Ciao environment: %s; Ciao mode from: %s"
             (if ciao-version-current
                 (abbreviate-file-name ciao-version-current)
               "none")
             (if dirs
                 (string-join (mapcar #'abbreviate-file-name dirs) ", ")
               "not loaded"))))

(defun ciao-version--mode-line-string ()
  (when (and ciao-version-mode-line
             (memq major-mode '(ciao-mode ciao-inferior-mode)))
    (format "[Ciao:%s] " (ciao-version--name ciao-version-current))))

(add-to-list 'mode-line-misc-info '(:eval (ciao-version--mode-line-string)))

(provide 'ciao-switch-version)
;; * End
