;; -*- lexical-binding: nil -*-

;; (setq gptel-model 'gpt-4o-mini)

(setq emacs-lisp-format-on-save nil)

(setq javascript-backend 'lsp)
(setq javascript-fmt-on-save t)
(setq javascript-fmt-tool 'prettier)
(setq javascript-indent-level 2)
(setq js-indent-level 2)
(setq js2-mode-show-strict-warnings nil)
(setq json-reformat:indent-width 2)
(setq lsp-clients-typescript-prefer-use-project-ts-server t)
(setq typescript-backend 'lsp)
(setq typescript-fmt-on-save t)
(setq typescript-fmt-tool 'prettier)
(setq typescript-indent-level 2)

(setq web-mode-markup-indent-offset 2)
(setq web-mode-css-indent-offset 2)
(setq web-mode-code-indent-offset 2)

(add-to-list 'major-mode-remap-alist
             '(yaml-mode . yaml-ts-mode))

(add-hook 'yaml-ts-mode-hook #'hs-minor-mode)

(setq org-agenda-files '("~/Org/Tasks.org" "~/Org/Journal/"))
(setq org-archive-location "~/Org/Archive.org::datetree/")
(setq org-ellipsis " ▾")
(setq org-enable-org-journal-support t)
(setq org-hide-emphasis-markers t)
(setq org-journal-dir "~/Org/Journal/")
(setq org-journal-file-format "%Y-%m-%d.org")
(setq org-journal-time-format "")
(setq org-journal-time-prefix "** TODO ")
(setq org-log-done 'time)
(setq org-log-into-drawer t)
(setq org-refile-targets '((org-agenda-files :maxlevel . 1)))
(setq org-superstar-headline-bullets-list '("" "●" "○" "◦" "•" "◦" "•"))
(setq org-superstar-item-bullet-alist '((?+ . ?•) (?* . ?•) (?- . ?•)))
(setq org-tags-column 1)
(setq org-todo-keywords '((sequence "TODO" "|" "DONE" "REJECTED")))

(setq mu4e-installation-path (getenv "MU4E_DIR"))
(setq mu4e-get-mail-command
  (if jake/is-cleo
      "mbsync -c $XDG_CONFIG_HOME/isync/mbsyncrc -a"
      "mbsync -c $XDG_CONFIG_HOME/isync/mbsyncrc personal"))
(setq mu4e-update-interval (* 5 60))
(setq mu4e-change-filenames-when-moving t)

(setq git-commit-summary-max-length 50)
(setq git-enable-magit-delta-plugin t)
(setq git-magit-status-fullscreen t)
(setq magit-delta-hide-plus-minus-markers nil)
(add-hook 'git-commit-mode-hook
          (lambda ()
            (setq fill-column 72)))

(setq slack-enable-global-mode-string t)
(setq slack-modeline-count-only-subscribed-channel nil)
(setq slack-prefer-current-team t)
(setq slack-render-profile-images-p nil)

(defun jake/slack-hook ()
  ;; Don't uncomnment these hl lines, they break the package for some reason. But we definitely do want to make that work at some point
  ;; (hl-todo-mode 0)
  ;; (hl-line-mode 0)
  (variable-pitch-mode 1)
  (visual-fill-column-mode 1)
  (visual-line-mode 1)
  (setq visual-fill-column-width 120))

(add-hook 'slack-message-buffer-mode-hook #'jake/slack-hook)

(setq shell-default-height 30)
(setq shell-default-position 'bottom)
