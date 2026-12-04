;;; config-tools.el --- Tools and integrations -*- lexical-binding: t; -*-

;;; =========================================================================
;;; TRAMP — remote file optimisations (verbatim from config.el §4)
;;; =========================================================================

(use-package tramp
  :ensure nil
  :custom
  (remote-file-name-inhibit-locks t)
  (tramp-use-scp-direct-remote-copying t)
  (remote-file-name-inhibit-auto-save-visited t)
  (tramp-copy-size-limit (* 1024 1024))
  (tramp-verbose 2)
  (tramp-default-method "rsync")
  (tramp-use-connection-share nil)
  (tramp-persistency-file-name (expand-file-name "tramp" my/local-dir))
  :config
  (connection-local-set-profile-variables
   'remote-direct-async-process
   '((tramp-direct-async-process . t)))
  (connection-local-set-profiles
   '(:application tramp :protocol "scp") 'remote-direct-async-process)
  (connection-local-set-profiles
   '(:application tramp :protocol "ssh") 'remote-direct-async-process)
  (connection-local-set-profiles
   '(:application tramp :protocol "rsync") 'remote-direct-async-process)
  ;; compile adds a hook that disables SSH ControlMaster; remove it.
  (with-eval-after-load 'compile
    (remove-hook 'compilation-mode-hook
                 #'tramp-compile-disable-ssh-controlmaster-options)))

;; Shared remote memoization helper (verbatim from config.el).
(defun memoize-remote (key cache orig-fn &rest args)
  "Memoize a value when KEY is a remote path."
  (if (and key (file-remote-p key))
      (if-let ((current (assoc key (symbol-value cache))))
          (cdr current)
        (let ((current (apply orig-fn args)))
          (set cache (cons (cons key current) (symbol-value cache)))
          current))
    (apply orig-fn args)))

(defcustom my/eglot-remote-never-modes '(sh-mode bash-ts-mode)
  "Major modes that never start eglot on remote files, without prompting."
  :type '(repeat symbol)
  :group 'eglot)

(defvar my/eglot-remote--session-always nil
  "Modes approved for eglot on remote files for this Emacs session.")

(defvar my/eglot-remote--session-never nil
  "Modes blocked from eglot on remote files for this Emacs session.")

(defun my/eglot-ensure-unless-remote ()
  "Start eglot, prompting before starting on a remote file.

On remote files, modes in `my/eglot-remote-never-modes' are silently
skipped.  Session-level decisions are honoured.  Otherwise prompts:
  y   start eglot for this file
  n   skip eglot for this file
  a   always start eglot for this mode this session
  N   never start eglot for this mode this session"
  (if (not (file-remote-p (or buffer-file-name default-directory)))
      (eglot-ensure)
    (let ((mode major-mode))
      (cond
       ((memq mode my/eglot-remote-never-modes) nil)
       ((memq mode my/eglot-remote--session-never) nil)
       ((memq mode my/eglot-remote--session-always) (eglot-ensure))
       (t
        (pcase (read-char-choice
                (format "Start eglot on remote %s? [y]es [n]o [a]lways [N]ever-for-type: "
                        mode)
                '(?y ?n ?a ?N))
          (?y (eglot-ensure))
          (?n nil)
          (?a (push mode my/eglot-remote--session-always) (eglot-ensure))
          (?N (push mode my/eglot-remote--session-never) nil)))))))

;; Memoize project-current for remote paths to avoid repeated TRAMP lookups.
(defvar my/project-current-cache nil)
(defun my/memoize-project-current (orig &optional prompt directory)
  (let* ((dir (or directory project-current-directory-override default-directory))
         ;; `my/tramp-optimization-hook' buffer-locally nils `vc-handled-backends'
         ;; on remote buffers.  If we're resolving a *local* project (e.g.
         ;; switching projects from a remote buffer), that stale buffer-local
         ;; value would leak in and make project-try-vc fail to find a real
         ;; local repo, which then gets deleted from the known-projects list.
         (vc-handled-backends (if (file-remote-p dir)
                                  vc-handled-backends
                                (default-value 'vc-handled-backends))))
    (memoize-remote dir 'my/project-current-cache orig prompt directory)))
(advice-add 'project-current :around #'my/memoize-project-current)

;; Strip heavy features on remote buffers (adapted from config.el §4).
(defun my/tramp-optimization-hook ()
  "Disable expensive features when visiting remote files."
  (when (file-remote-p default-directory)
    (setq-local vc-handled-backends nil)
    (display-line-numbers-mode -1)
    (when (fboundp 'diff-hl-mode) (diff-hl-mode -1))
    (when (fboundp 'flymake-mode) (flymake-mode -1))
    (when (fboundp 'flyspell-mode) (flyspell-mode -1))
    (eldoc-mode -1)
    (when (boundp 'doom-modeline-buffer-file-name-style)
      (setq-local doom-modeline-buffer-file-name-style 'file-name))))

(add-hook 'find-file-hook  #'my/tramp-optimization-hook)
(add-hook 'dired-mode-hook #'my/tramp-optimization-hook)

;;; =========================================================================
;;; EGLOT — LSP client (built-in Emacs 29+)
;;; Individual server registrations live in each lang-*.el file.
;;; =========================================================================

(use-package eglot
  :ensure nil
  :custom
  (eglot-autoshutdown t)
  (eglot-confirm-server-initiated-edits nil)
  (eglot-events-buffer-size 0)
  (eglot-sync-connect 1)
  :config
  ;; Ignore .zarr directories from file-watching (replaces lsp-file-watch-ignored-directories).
  ;; eglot-ignored-directories was added in eglot 1.17; guard for older builds.
  (when (boundp 'eglot-ignored-directories)
    (add-to-list 'eglot-ignored-directories "\\.zarr"))
  ;; If an edit's before-change hook runs but its after-change hook never
  ;; does (an aborted edit), `eglot--recent-changes' keeps a half-built
  ;; entry with markers in it. Every later didChange then fails in
  ;; json-serialize ("Wrong type argument: consp, #<marker ...>") and the
  ;; server's copy of the buffer goes stale. When that happens, send the
  ;; whole buffer instead.
  (defun my/eglot--sanitize-recent-changes (&rest _)
    (when (and (consp eglot--recent-changes)
               (seq-some (lambda (c) (not (integerp (nth 2 c))))
                         eglot--recent-changes))
      (setq eglot--recent-changes :emacs-messup)))
  (advice-add 'eglot--signal-textDocument/didChange :before
              #'my/eglot--sanitize-recent-changes))

;;; =========================================================================
;;; TREESIT-AUTO — automatic tree-sitter grammar management
;;; Handles +tree-sitter across all lang modules.
;;; =========================================================================

(use-package treesit
  :ensure nil
  :custom
  (treesit-extra-load-path (list (expand-file-name "tree-sitter/" my/local-dir)))
  :config
  (setq treesit--install-language-grammar-out-dir-history
        (list (expand-file-name "tree-sitter/" my/local-dir))))

(use-package treesit-auto
  :custom (treesit-auto-install 'prompt)
  :config
  (treesit-auto-add-to-auto-mode-alist 'all)
  (global-treesit-auto-mode))

;;; =========================================================================
;;; AVY — character-based jump navigation
;;; =========================================================================

(use-package avy
  :custom
  (avy-keys '(?a ?o ?e ?u ?i ?d ?h ?t ?n ?s))
  (avy-all-windows nil)       ; jump in current window by default
  (avy-all-windows-alt t)     ; C-u prefix jumps across all windows
  (avy-background t)          ; dim background during avy jump
  (avy-single-candidate-jump nil) ; always show jump target, even for one match
  :config
  (defun avy-zap-up-to-char ()
    "Prompt for a char, zap up to (but not including) the selected instance."
    (interactive)
    (let ((start (point)))
      (avy-with avy-zap-up-to-char
        (call-interactively #'avy-goto-char)
        (kill-region start (point)))))
  (keymap-global-set "<remap> <zap-to-char>" #'avy-zap-up-to-char))

;;; =========================================================================
;;; MAGIT + FORGE
;;; =========================================================================

(use-package magit
  :custom
  (magit-tramp-pipe-stty-settings 'pty)
  (magit-process-find-password-functions '(magit-process-password-auth-source))
  :bind (:map my/vc-map
              ("/" . magit-dispatch)
              ("." . magit-file-dispatch)
              ("g" . magit-status)
              ("G" . magit-status-here)
              ("B" . magit-blame-addition)
              ("C" . magit-clone)
              ("F" . magit-fetch)
              ("L" . magit-log-buffer-file)
              ("S" . magit-stage-file)
              ("U" . magit-unstage-file)
              ("R" . vc-revert))
  :config
  ;; Memoize magit-toplevel for remote directories.
  (defvar magit-toplevel-cache nil)
  (defun memoize-magit-toplevel (orig &optional directory)
    (memoize-remote (or directory default-directory)
                    'magit-toplevel-cache orig directory))
  (advice-add 'magit-toplevel :around #'memoize-magit-toplevel))

(use-package forge
  :after magit
  :bind (:map my/vc-map
              ("'" . forge-dispatch)))

(use-package magit-lfs :after magit)

(use-package vc-jj
  :init (add-to-list 'vc-handled-backends 'JJ))

(use-package majutsu
  :ensure (:host github :repo "0WD0/majutsu"))

(use-package git-gutter
  :hook (prog-mode . git-gutter-mode)
  :config
  (setq git-gutter:update-interval 0.02))

(use-package git-gutter-fringe
  :config
  (fringe-helper-define 'git-gutter-fr:added '(center repeated)
    "XXX....."
    "XXX....."
    "XXX....."
    "XXX.....")
  (fringe-helper-define 'git-gutter-fr:modified '(center repeated)
    "XXX....."
    "XXX....."
    "XXX....."
    "XXX.....")
  (fringe-helper-define 'git-gutter-fr:deleted 'bottom
    "X......."
    "XX......"
    "XXX....."
    "XXXX...."
    "XXXXX..."
    "XXXXXX.."
    "XXXXXXX."
    "XXXXXXXX"
    "XXXXXXX."
    "XXXXXX.."
    "XXXXX..."
    "XXXX...."
    "XXX....."
    "XX......"
    "X......."))

;;; =========================================================================
;;; GIT-LINK (C-c v l)
;;; =========================================================================

(use-package git-link
  :bind (:map my/vc-map
              ("l" . git-link)))

;;; =========================================================================
;;; DOCKER
;;; =========================================================================

(use-package docker)

;;; =========================================================================
;;; AGENT-SHELL — Claude over ACP (C-c o a)
;;; Talks to the `claude-agent-acp' adapter (npm), which uses the Claude
;;; subscription login from `claude' (agent-shell's default auth).
;;; =========================================================================

(use-package agent-shell
  :bind ((:map my/open-map
               ("a" . agent-shell)            ; start, reuse, or toggle
               ("A" . agent-shell-new-shell)) ; always a fresh session
         (:map my/code-map
               ("s" . agent-shell-send-dwim))) ; region or error at point
  :custom
  ;; Claude is the only agent offered, so no picker on start.
  (agent-shell-agent-configs '(agent-shell-anthropic-make-claude-code-config))
  (agent-shell-preferred-agent-config 'claude-code)
  ;; Open shells as a bottom popup rather than replacing the current
  ;; window; popper (config-windows.el) then manages toggle/cycle/dismiss.
  (agent-shell-display-action
   '((display-buffer-reuse-window display-buffer-at-bottom)
     (window-height . 0.30))))

;;; =========================================================================
;;; IGIST — GitHub Gists (SPC n g → C-c n g)
;;; =========================================================================

(use-package igist
  :bind (:map my/notes-map
              ("g" . igist-dispatch)))


;;; =========================================================================
;;; DWIM-SHELL-COMMAND
;;; =========================================================================

(use-package dwim-shell-command
  :bind (([remap shell-command] . dwim-shell-command)
         :map dired-mode-map
         ([remap dired-do-async-shell-command] . dwim-shell-command)
         ([remap dired-do-shell-command]       . dwim-shell-command)
         ([remap dired-smart-shell-command]    . dwim-shell-command)))

;; dwim-shell-commands.el ships inside the dwim-shell-command package.
(use-package dwim-shell-commands
  :ensure nil
  :after dwim-shell-command)

;;; =========================================================================
;;; EDIT-SERVER — edit browser text areas in Emacs
;;; =========================================================================

(use-package edit-server
  :commands edit-server-start
  :init
  (if after-init-time
      (edit-server-start)
    (add-hook 'eplaca-after-init-hook #'edit-server-start))
  :custom
  (edit-server-new-frame-alist
   '((name . "Edit with Emacs FRAME")
     (top . 200) (left . 200)
     (width . 80) (height . 25)
     (minibuffer . t) (menu-bar-lines . t))))

;;; =========================================================================
;;; DAPE — debugger (replaces dap-mode; works without lsp-mode)
;;; =========================================================================

(use-package dape
  :hook
  ((kill-emacs . dape-breakpoint-save)
   (eplaca-after-init . dape-breakpoint-load))
  :bind ("C-c D" . my/dape-tmenu)
  :custom
  (dape-default-breakpoints-file (expand-file-name "dape-breakpoints" my/local-dir))
  :config
  (add-hook 'dape-on-stopped-hooks #'dape-info)
  (add-hook 'dape-on-stopped-hooks #'dape-repl)

  ;; Control-panel transient replacing the old my/dape-map prefix keymap:
  ;; stepping keeps the menu open, so n/n/n works without re-pressing C-c D.
  (transient-define-prefix my/dape-tmenu ()
    "Dape debugger control panel."
    [["Stepping"
      ("n" "Next" dape-next :transient t)
      ("s" "Step in" dape-step-in :transient t)
      ("o" "Step out" dape-step-out :transient t)
      ("c" "Continue" dape-continue :transient t)
      ("p" "Pause" dape-pause :transient t)]
     ["Breakpoints"
      ("b" "Toggle" dape-breakpoint-toggle :transient t)
      ("B" "Remove all" dape-breakpoint-remove-all :transient t)]
     ["Inspect"
      ("e" "Evaluate" dape-evaluate-expression)
      ("w" "Watch dwim" dape-watch-dwim)
      ("i" "Info buffers" dape-info)
      ("R" "REPL" dape-repl)]
     ["Session"
      ("d" "Start" dape)
      ("r" "Restart" dape-restart)
      ("q" "Quit" dape-quit)
      ("D" "Disconnect" dape-disconnect-quit)]]))

;;; =========================================================================
;;; SMERGE — merge conflict resolution transient (C-c v m)
;;; =========================================================================

(use-package smerge-mode
  :ensure nil
  :bind (:map my/vc-map ("m" . my/smerge-menu))
  :config
  (transient-define-prefix my/smerge-tmenu ()
    "Resolve merge conflicts with smerge."
    [["Navigate"
      ("n" "Next conflict" smerge-next :transient t)
      ("p" "Previous conflict" smerge-prev :transient t)]
     ["Keep"
      ("u" "Upper (ours)" smerge-keep-upper :transient t)
      ("l" "Lower (theirs)" smerge-keep-lower :transient t)
      ("b" "Base" smerge-keep-base :transient t)
      ("a" "All" smerge-keep-all :transient t)
      ("RET" "At point" smerge-keep-current :transient t)]
     ["Diff"
      ("<" "Base/upper" smerge-diff-base-upper)
      ("=" "Upper/lower" smerge-diff-upper-lower)
      (">" "Base/lower" smerge-diff-base-lower)
      ("E" "Ediff" smerge-ediff)]
     ["Other"
      ("R" "Refine" smerge-refine :transient t)
      ("C" "Combine with next" smerge-combine-with-next)
      ("r" "Auto-resolve" smerge-resolve :transient t)
      ("k" "Kill current" smerge-kill-current :transient t)]])

  (defun my/smerge-menu ()
    "Open the smerge menu, enabling `smerge-mode' if the buffer has conflicts."
    (interactive)
    (unless smerge-mode
      (if (save-excursion
            (goto-char (point-min))
            (re-search-forward "^<<<<<<< " nil t))
          (smerge-mode 1)
        (user-error "No merge conflict markers in this buffer")))
    (my/smerge-tmenu)))

;;; =========================================================================
;;; EROS — eval overlays for :tools eval +overlay
;;; =========================================================================

(use-package eros
  :hook (emacs-lisp-mode . eros-mode))

;;; =========================================================================
;;; PDF-TOOLS
;;; =========================================================================

(use-package pdf-tools
  :magic ("%PDF" . pdf-view-mode)
  :config (pdf-tools-install :no-query))

;;; =========================================================================
;;; LOOKUP — xref + dumb-jump + dash-docs + dictionary
;;; =========================================================================

(use-package dumb-jump
  :config
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate))

(use-package dash-docs
  :custom
  (dash-docs-browser-func #'eww)
  (dash-docs-enable-debugging nil))

(use-package consult-dash
  :after (consult dash-docs)
  :bind (:map my/lookup-map
              ("d" . consult-dash)))

(use-package dictionary
  :ensure nil
  :custom (dictionary-server "dict.org")
  :bind (:map my/lookup-map
              ("w" . dictionary-search)))

;; Hoogle search — replaces (+lookup-provider-url-alist '("Hoogle" ...))
(defun my/hoogle-search (query)
  "Search Hoogle for QUERY."
  (interactive "sHoogle: ")
  (browse-url (format "https://hoogle.mangoiv.com/?q=%s" (url-encode-url query))))
(keymap-set my/lookup-map "h" #'my/hoogle-search)

;;; =========================================================================
;;; DENOTE — note-taking ecosystem (from tools/denote custom module)
;;; =========================================================================

(use-package denote
  :hook
  ((eplaca-after-init . denote-rename-buffer-mode)
   (dired-mode . denote-dired-mode))
  :custom
  (denote-directory (expand-file-name "~/notes/"))
  :bind (:map my/denote-map
              ("d" . denote)
              ("j" . denote-journal-new-or-existing-entry)
              ("n" . denote-open-or-create)
              ("t" . denote-date)
              ("+" . denote-subdirectory)
              :map my/denote-bk-map
              ("r" . denote-rename-file)
              ("f" . denote-rename-file-using-front-matter)
              ("k" . denote-rename-file-keywords)
              :map my/denote-link-map
              ("i" . denote-link)
              ("h" . denote-org-link-to-heading)
              ("b" . denote-backlinks)
              ("g" . denote-find-backlink)
              ("o" . denote-org-dblock-insert-backlinks)))

(use-package denote-journal
  :after denote
  :custom
  (denote-journal-keyword "labnotes")
  (denote-journal-directory (expand-file-name "~/notes/labnotes"))
  (denote-journal-title-format 'day-date-month-year))

(use-package denote-review
  :after denote)

(use-package denote-org
  :after denote
  :custom
  (denote-org-store-link-to-heading 'id))

(use-package consult-notes
  :commands (consult-notes consult-notes-search-in-all-notes)
  :bind (:map my/denote-search-map
              ("n" . consult-notes)
              ("s" . consult-notes-search-in-all-notes)
              :map my/notes-map
              ("f" . consult-notes)
              ("s" . consult-notes-search-in-all-notes))
  :config
  (consult-notes-org-headings-mode)
  (consult-notes-denote-mode)
  (setopt consult-notes-denote-files-function
          (lambda () (denote-directory-files nil t t))))

;;; =========================================================================
;;; CYLC-MODE
;;; =========================================================================

;; cylc-mode lives inside the cylc-flow repo; use :ensure to pass the recipe.
(use-package cylc-mode
  :ensure (:host github :repo "cylc/cylc-flow"
                 :files ("cylc/flow/etc/syntax/cylc-mode.el"))
  :mode ("\\.cylc\\'" "suite.*\\.rc\\'"))

;;; =========================================================================
;;; CMAKE-MODE
;;; =========================================================================

(use-package cmake-mode)

;;; =========================================================================
;;; OX-SLACK — Org export to Slack format
;;; =========================================================================

(use-package ox-slack
  :after org)


;;; =========================================================================
;;; DIRED-RSYNC — Rsync transfer in dired
;;; =========================================================================

(use-package dired-rsync-transient
  :bind (:map dired-mode-map
              ("C-c C-r" . dired-rsync-transient))
  :config
  (defun my/dired-rsync-pop-to-buffer (&rest _)
    "Pop to the most recently created dired-rsync process buffer."
    (when-let ((buf (car (dired-rsync--get-active-buffers))))
      (pop-to-buffer buf)))
  (add-to-list 'display-buffer-alist
               '("^\\*rsync @"
                 (display-buffer-reuse-window display-buffer-pop-up-window)
                 (window-height . 0.3)
                 (reusable-frames . visible)))
  (with-eval-after-load 'popper
    (add-to-list 'popper-reference-buffers "^\\*rsync @"))
  (advice-add 'dired-rsync :after #'my/dired-rsync-pop-to-buffer))

(provide 'config-tools)
;;; config-tools.el ends here
