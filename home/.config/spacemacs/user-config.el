;; -*- lexical-binding: nil -*-

(setq backup-directory-alist `(("." . "~/.config/emacs/backups")))
(setq auto-save-file-name-transforms `((".*" "~/.config/emacs/autosaves/" t)))
(setq backup-by-copying t) ; Avoid symlinks getting messed up
(setq create-lockfiles nil)

(if jake/is-linux
    (progn (define-key evil-normal-state-map (kbd "C-v") #'spacemacs/evil-mc-paste-after)
           (define-key evil-insert-state-map (kbd "C-v") #'spacemacs/evil-mc-paste-after)))

(add-to-list 'custom-theme-load-path "~/.config/spacemacs/")

(load-theme 'jakewave t)
(load-theme 'jakewave t)

(setq dotspacemacs-startup-banner "~/.config/spacemacs/vaporwave-sun.png")
(setq lsp-ui-doc-border "#200933")

;; need proportional width for nerdfonts or they overlap
(setq nerd-icons-font-family "MonaspiceNe Nerd Font Propo")

(setq shr-use-colors nil)

(defun my/shr-heading-prioritize-face (orig-fun dom &rest types)
  "Ensure heading faces take precedence over `shr-text' in `shr-heading'."
  (let ((start (point)))
    (apply orig-fun dom types)
    (let ((end (point)))
      (save-excursion
        (goto-char start)
        (while (< (point) end)
          (let* ((next (next-single-property-change (point) 'face nil end))
                 (face (get-text-property (point) 'face)))
            (when (and (listp face) (memq 'shr-text face))
              (put-text-property
               (point) next 'face
               (append (remq 'shr-text face) '(shr-text))))
            (goto-char next)))))))

(advice-add 'shr-heading :around #'my/shr-heading-prioritize-face)

;; (use-package ai-code
;;   :config
;;   (ai-code-set-backend  'claude-code-ide)
;;   (global-set-key (kbd "C-c a") #'ai-code-menu)
;;   (with-eval-after-load 'magit
;;     (ai-code-magit-setup-transients)))
;; ;; ai-code-interfact uses claude-code as a wrapper for other ais
;; (setq claude-code-terminal-backend 'vterm)

;; (claude-code-ide-emacs-tools-setup)

;; (spacemacs/set-leader-keys "oac" 'claude-code-ide)

;; (defun my-open-chat-gpt ()
;;   (interactive)
;;   (gptel "*ChatGPT*")
;;   (let ((buffer (get-buffer "*ChatGPT*")))
;;     (switch-to-buffer buffer)))

;; (spacemacs/set-leader-keys
;;   "oag" 'my-open-chat-gpt)

(with-eval-after-load 'auth-source
  (auth-source-pass-enable))

(defun jake/github-codeowners-this-file ()
  "Message the result of running github-codeowners on this file"
  (interactive)
  (projectile-with-default-dir (projectile-acquire-root)
    (let* ((this-file (spacemacs/projectile-copy-file-path))
           (codeowner (shell-command-to-string (concat "bin/cleo-codeowners find_owner " this-file))))
      (message codeowner))))

(spacemacs/set-leader-keys
  "oo" 'jake/github-codeowners-this-file)

(with-eval-after-load 'bug-reference
  (remove-hook 'prog-mode-hook #'bug-reference-prog-mode))

(setq sh-basic-offset 2)

(spacemacs/set-leader-keys "off" 'hs-toggle-hiding)
(spacemacs/set-leader-keys "ofl" 'hs-hide-level)
(spacemacs/set-leader-keys "ofa" 'hs-show-all)

(defun jake/set-fill-column ()
  (setq fill-column 100))

(add-hook 'prog-mode-hook #'jake/set-fill-column)

(with-eval-after-load 'highlight-parentheses
  (setq highlight-parentheses-colors nil))

(global-set-key (kbd "s-<return>") 'company-complete)

(defun jake-disable-company-for-symbols (func &rest args)
  "Prevent Company from triggering if the current word starts with `:`"
  (if (and (derived-mode-p 'ruby-base-mode)
           (looking-back ":[[:alnum:]_]*" (line-beginning-position)))
      nil
    (apply func args)))

(advice-add 'company--should-complete :around #'jake-disable-company-for-symbols)

(setq lsp-enable-on-type-formatting nil)
(setq lsp-enable-symbol-highlighting nil)
(setq lsp-ui-doc-show-with-cursor nil)
(setq lsp-lens-enable nil)
(setq lsp-ui-sideline-enable nil)
(setq lsp-eldoc-enable-hover nil)
(setq lsp-modeline-diagnostics-enable nil)
(setq lsp-signature-auto-activate nil)

(setq flycheck-pos-tip-max-width 80)
(setq flycheck-pos-tip-mode t)
(setq pos-tip-border-width 0)
(setq pos-tip-internal-border-width 4)
(setq pos-tip-tab-width 80)

(setq treesit-font-lock-level 4)

(add-hook 'after-init-hook #'global-mise-mode)
(require 'mise)
(global-mise-mode)

(add-hook 'inf-ruby-mode-hook
          (lambda()
            (let ((p "\\|\\(^\\[cleo\\]\\[development\\] main:[0-9]+> *\\)"))
              (setq inf-ruby-first-prompt-pattern
                    (concat inf-ruby-first-prompt-pattern p))
              (setq inf-ruby-prompt-pattern
                    (concat inf-ruby-prompt-pattern p)))))

(eval-after-load "hideshow"
  '(add-to-list 'hs-special-modes-alist
     `(ruby-base-mode
        ,(rx (or "def" "class" "module" "do" "{" "[")) ; Block start
        ,(rx (or "}" "]" "end"))                       ; Block end
        ,(rx (or "#" "=begin"))                        ; Comment start
        ruby-forward-sexp nil)))

(setq lsp-rubocop-use-bundler t)
(setq flycheck-disabled-checkers '(ruby-reek))

(add-to-list 'major-mode-remap-alist '(ruby-mode . ruby-ts-mode))
(add-hook 'ruby-base-mode-hook #'lsp-deferred)

(setq lsp-disabled-clients '(rubocop-ls ruby-ls sorbet-ls))

(assq-delete-all 'ruby-Test::Unit compilation-error-regexp-alist-alist)
(add-to-list 'compilation-error-regexp-alist-alist '(ruby-Test::Unit "^ +\\([^ (].*\\):\\([1-9][0-9]*\\):in " 1 2))
(assoc 'ruby-Test::Unit compilation-error-regexp-alist-alist)

(defface jake-sorbet-sig
  '((t (:inherit font-lock-comment-face)))
  "Sorbet signature"
  :group 'jakewave-faces)

(defun jake-ruby-fontify-sigs (start end)
  "Paint Sorbet `sig' blocks between START and END as comments."
  (when (treesit-parser-list)
    (pcase-dolist (`(,name . ,node)
                   (treesit-query-capture
                    (treesit-buffer-root-node 'ruby)
                    '((call method: (identifier) @_m
                            block: (_)
                            (:equal @_m "sig"))
                      @sig)
                    start end))
      (when (and (eq name 'sig)
                 (not (treesit-node-check node 'has-error)))
        (let ((node-beg (treesit-node-start node))
              (node-end (treesit-node-end node)))
          (remove-text-properties node-beg node-end '(face nil font-lock-face nil))
          (put-text-property node-beg node-end 'face 'jake-sorbet-sig)
          (put-text-property node-beg node-end 'font-lock-multiline t))))))

(add-hook 'ruby-ts-mode-hook
          (lambda ()
            (add-hook 'jit-lock-functions #'jake-ruby-fontify-sigs t t)
            (font-lock-flush)))

(with-eval-after-load 'lsp-mode
  (setq lsp-diagnostics-provider :flycheck)
  (lsp-flycheck-add-mode 'typescript-tsx-mode)
  (lsp-flycheck-add-mode 'typescript-mode))

(defun jake/tsx-prime-flycheck-from-lsp ()
  (remove-hook 'lsp-diagnostics-updated-hook
               #'jake/tsx-prime-flycheck-from-lsp
               t)
  (when (derived-mode-p 'typescript-mode 'typescript-tsx-mode)
    (flycheck-buffer)))

(defun jake/use-lsp-checker-for-tsx ()
  (when (derived-mode-p 'typescript-mode 'typescript-tsx-mode)
    (setq-local flycheck-checker 'lsp)
    (flycheck-add-next-checker 'lsp 'javascript-eslint)
    (add-hook 'lsp-diagnostics-updated-hook
              #'jake/tsx-prime-flycheck-from-lsp
              nil
              t)))

(add-hook 'lsp-managed-mode-hook #'jake/use-lsp-checker-for-tsx)

(with-eval-after-load 'treesit
  (add-to-list 'treesit-language-source-alist
               '(typespec "https://github.com/happenslol/tree-sitter-typespec")))

(add-hook 'dired-mode-hook 'diredfl-mode)

(with-eval-after-load 'evil
  (dolist (mapping
           '((evil-next-line . evil-next-visual-line)
             (evil-previous-line . evil-previous-visual-line)
             (evil-beginning-of-line . evil-beginning-of-visual-line)
             (evil-end-of-line . evil-end-of-visual-line)))
    (define-key visual-line-mode-map
                (vector 'remap (car mapping))
                (cdr mapping))))

;; TODO: a lot of this is shared with Org mode, can the code by dryed?
(defun my-markdown-mode-hook ()
  (auto-fill-mode 0)
  (face-remap-set-base 'hl-line nil)
  (hl-todo-mode 0)
  (markdown-toggle-markup-hiding t)
  (variable-pitch-mode 1)
  (visual-fill-column-mode 1)
  (visual-line-mode 1)
  (setq evil-auto-indent nil
        visual-fill-column-width 120
        visual-fill-column-center-text t))

(add-hook 'markdown-mode-hook 'my-markdown-mode-hook)

(defun my-org-mode-hook ()
  (auto-fill-mode 0)
  (face-remap-set-base 'hl-line nil)
  (org-indent-mode)
  (variable-pitch-mode 1)
  (visual-fill-column-mode 1)
  (visual-line-mode 1)
  (setq evil-auto-indent nil
        visual-fill-column-width 120
        visual-fill-column-center-text t))

(add-hook 'org-mode-hook 'my-org-mode-hook)

(setq
  message-send-mail-function 'smtpmail-send-it
  smtpmail-smtp-server "smtp.gmail.com"
  smtpmail-smtp-service 587
  smtpmail-stream-type 'starttls
  smtpmail-debug-info t)

(with-eval-after-load 'mu4e
  (let ((cleo-mu4e-context
         (make-mu4e-context
          :name "Cleo"
          :match-func
          (lambda (msg)
            (when msg
              (string-prefix-p "/cleo" (mu4e-message-field msg :maildir))))
          :vars '((user-mail-address . "jake@meetcleo.com")
                  (user-full-name . "Jake Prime")
                  (mu4e-refile-folder . "/cleo/_Archive")
                  (mu4e-sent-folder . "/cleo/[Gmail]/Sent Mail")
                  (mu4e-trash-folder . "/cleo/[Gmail]/Bin")
                  (mu4e-alert-interesting-mail-query . "flag:unread AND maildir:/cleo/Inbox")
                  (smtpmail-smtp-user . "jake@meetcleo.com"))))
        (personal-mu4e-context
         (make-mu4e-context
          :name "Personal"
          :match-func
          (lambda (msg)
            (when msg
              (string-prefix-p "/personal" (mu4e-message-field msg :maildir))))
          :vars '((user-mail-address . "jake@jakeprime.com")
                  (user-full-name . "Jake Prime")
                  (mu4e-refile-folder . "/personal/_Archive")
                  (mu4e-sent-folder . "/personal/[Google Mail]/Sent Mail")
                  (mu4e-trash-folder . "/personal/[Google Mail]/Bin")
                  (mu4e-alert-interesting-mail-query . "flag:unread AND maildir:/personal/Inbox")
                  (smtpmail-smtp-user . "jake.prime@gmail.com")))))
    (setq mu4e-contexts
          (if jake/is-cleo
              (list personal-mu4e-context cleo-mu4e-context)
            (list personal-mu4e-context))))

  (setq mu4e-context-policy 'pick-first)
  (setq mu4e-modeline-all-clear '("C:" . "󰄰 "))
  (setq mu4e-modeline-new-items '("N:" . "󰈸 "))
  (setq mu4e-modeline-read-items '("R:" . " "))
  (setq mu4e-modeline-unread-items '("U:" . " "))

  (let ((personal-mailbox '(:maildir "/personal/Inbox" :key ?p :name "Personal" :hide t))
        (cleo-mailbox '(:maildir "/cleo/Inbox" :key ?c :name "Cleo" :hide t)))
    (setq mu4e-maildir-shortcuts
          (if jake/is-cleo
              (list cleo-mailbox personal-mailbox)
              (list personal-mailbox)))))

(with-eval-after-load 'mu4e
  (setf (alist-get 'refile mu4e-marks)
        '(:char ("r" . "▶")
          :prompt "refile"
          :show-target (lambda (target)
                         (if target target "Skip - sent message"))
          :dyn-target (lambda (target msg)
                        (let* ((maildir (mu4e-message-field msg :maildir))
                               (sent-folder (mu4e-get-sent-folder msg)))
                          (if (string= maildir sent-folder)
                              nil
                            (mu4e-get-refile-folder msg))))
          :action (lambda (docid msg target)
                    (if target
                        (mu4e--server-move docid
                                           (mu4e--mark-check-target target)
                                           "+S-N")
                      nil))))

  (setf (alist-get 'trash mu4e-marks)
        '(:char ("d" . "▼")
          :prompt "dtrash"
          :dyn-target (lambda (target msg) (mu4e-get-trash-folder msg))
          :action (lambda (docid msg target)
                    (mu4e--server-move docid
                                       (mu4e--mark-check-target target) "+S-N"))))

  (setf (alist-get 'something mu4e-marks)
        '(:char ("*" . "*")
          :prompt "*something"
          :action (mu4e-error "No action for deferred mark")))

  (setq mu4e-headers-attach-mark '("a" . "+"))
  (setq mu4e-headers-list-mark '("l" . "@"))
  (setq mu4e-headers-personal-mark '("p" . "."))
  (setq mu4e-headers-flagged-mark '("f" . "!"))
  (setq mu4e-headers-new-mark '("N" . "*"))

  (let ((personal-inbox
           '(:name "Personal inbox" :query "maildir:/personal/Inbox" :key 112
                   :type bookmarks :count 0 :unread 0 :delta-count 0 :delta-unread 0
                   :maildir nil :effective-query "flag:unread AND maildir:/cleo/Inbox"))
        (cleo-inbox
           '(:name "Cleo inbox" :query "maildir:/cleo/Inbox" :key 99
                   :type bookmarks :count 0 :unread 0 :delta-count 0 :delta-unread 0
                   :maildir nil :effective-query "flag:unread AND maildir:/personal/Inbox"))
        (unread
           '(:name "Unread messages" :query "flag:unread AND NOT flag:trashed" :key 117
                   :type bookmarks :count 0 :unread 0 :delta-count 0 :delta-unread 0
                   :maildir nil :effective-query "flag:unread AND NOT flag:trashed")))
    (setq mu4e-bookmarks
          (if jake/is-cleo
              (list personal-inbox cleo-inbox unread)
              (list personal-inbox unread)))))

(setq evil-escape-key-sequence [106 107])

(defalias 'forward-evil-word 'forward-evil-symbol)

(setq mac-right-option-modifier 'none)

(spacemacs/set-leader-keys "oi" 'ibuffer)

(setq vc-follow-symlinks t)

(defun jake-smerge-fix-markers (start end)
  "Strip all syntax highlighting from smerge conflict marker lines."
  (save-excursion
    (goto-char start)
    (while (re-search-forward
            "^\\(?:<<<<<<<\\|||||||\\|=======\\|>>>>>>>\\).*$"
            end t)
      (remove-text-properties (match-beginning 0) (match-end 0)
                              '(face nil font-lock-face nil))
      (put-text-property (match-beginning 0) (match-end 0)
                         'font-lock-face 'smerge-markers))))

(add-hook 'smerge-mode-hook
          (lambda ()
            (if smerge-mode
                (add-hook 'jit-lock-functions #'jake-smerge-fix-markers t t)
              (remove-hook 'jit-lock-functions #'jake-smerge-fix-markers t))
            (font-lock-flush)))

(if jake/is-linux
    (let ((env (shell-command-to-string "keychain -q --noask --eval --dir ~/.local/state/keychain")))
      (list (and env
                 (string-match "SSH_AUTH_SOCK[=\s]\"?\\([^\s;\n\"]*\\)" env)
                 (setenv       "SSH_AUTH_SOCK" (match-string 1 env)))
            (and env
                 (string-match "SSH_AGENT_PID[=\s]\"?\\([0-9]*\\)?" env)
                 (setenv       "SSH_AGENT_PID" (match-string 1 env)))
            (and env
                 (string-match "GPG_AGENT_INFO[=\s]\"?\\([^\s;\n\"]*\\)" env)
                 (setenv       "GPG_AGENT_INFO" (match-string 1 env))))))

(use-package transient-posframe
  :ensure t
  :init (transient-posframe-mode))

(setq doom-modeline-buffer-encoding 'nondefault)
(setq doom-modeline-env-enable-ruby nil)
(setq doom-modeline-env-version nil)
(setq doom-modeline-lsp nil)
(setq doom-modeline-time nil)

(setq lsp-modeline-code-action-fallback-icon "")
(setq lsp-progress-prefix " ")

(with-eval-after-load 'slack
  (slack-register-team
  :name "cleo-team"
  :default t
  :client-id "jake@meetcleo.com"
  :token (auth-source-pick-first-password
          :host "cleo-team.slack.com"
          :user "token")
  :cookie (auth-source-pick-first-password
            :host "cleo-team.slack.com"
            :user "cookie")))
