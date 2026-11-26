;;; config-editor.el --- Editor enhancements -*- lexical-binding: t; -*-

;;; =========================================================================
;;; APHELEIA — async code formatting on save
;;; =========================================================================

(use-package apheleia
  :config
  (apheleia-global-mode 1))

;;; =========================================================================
;;; YASNIPPET — snippet expansion
;;; =========================================================================

(use-package yasnippet
  :custom
  (yas-snippet-dirs (list (expand-file-name "snippets" user-emacs-directory)))
  :config
  (yas-global-mode 1))

(use-package yasnippet-snippets)

;;; =========================================================================
;;; AUTO-INSERT — file templates (built-in)
;;; =========================================================================

(use-package autoinsert
  :ensure nil
  :custom (auto-insert-query nil)
  :config (auto-insert-mode 1))

;;; =========================================================================
;;; HIDESHOW — code folding (built-in)
;;; =========================================================================

(use-package hideshow
  :ensure nil
  :hook (prog-mode . hs-minor-mode)
  :bind (:map hs-minor-mode-map
              ;; C-c h is the prefix; h/H/S/l hang off it.
              ("C-c h h" . hs-toggle-hiding)
              ("C-c h H" . hs-hide-all)
              ("C-c h S" . hs-show-all)
              ("C-c h l" . hs-hide-level)))

;;; =========================================================================
;;; OUTLINE — heading navigation, folding and restructuring transient (C-c O)
;;; Keys mirror outline's own C-c @ C-<key> bindings without the prefix.
;;; =========================================================================

(use-package outline
  :ensure nil
  :bind ("C-c O" . my/outline-menu)
  :config
  (transient-define-prefix my/outline-tmenu ()
    "Navigate, fold and restructure outline headings."
    [["Navigate"
      ("n" "Next heading" outline-next-visible-heading :transient t)
      ("p" "Previous heading" outline-previous-visible-heading :transient t)
      ("f" "Forward same level" outline-forward-same-level :transient t)
      ("b" "Backward same level" outline-backward-same-level :transient t)
      ("u" "Up a level" outline-up-heading :transient t)
      ("j" "Jump (consult)" consult-outline)]
     ["Show"
      ("TAB" "Cycle subtree" outline-cycle :transient t)
      ("<backtab>" "Cycle buffer" outline-cycle-buffer :transient t)
      ("a" "All" outline-show-all :transient t)
      ("e" "Entry" outline-show-entry :transient t)
      ("s" "Subtree" outline-show-subtree :transient t)
      ("i" "Children" outline-show-children :transient t)
      ("k" "Branches" outline-show-branches :transient t)]
     ["Hide"
      ("t" "Body (headings only)" outline-hide-body :transient t)
      ("c" "Entry" outline-hide-entry :transient t)
      ("d" "Subtree" outline-hide-subtree :transient t)
      ("l" "Leaves" outline-hide-leaves :transient t)
      ("q" "Sublevels (N)" outline-hide-sublevels :transient t)
      ("o" "Other" outline-hide-other :transient t)]
     ["Edit"
      ("^" "Move subtree up" outline-move-subtree-up :transient t)
      ("v" "Move subtree down" outline-move-subtree-down :transient t)
      ("<" "Promote" outline-promote :transient t)
      (">" "Demote" outline-demote :transient t)
      ("RET" "Insert heading" outline-insert-heading)
      ("@" "Mark subtree" outline-mark-subtree)]])

  (defun my/outline-menu ()
    "Open the outline menu, enabling `outline-minor-mode' if needed.
Folding needs the mode's invisibility spec, so buffers not derived
from `outline-mode' get the minor mode switched on first."
    (interactive)
    (unless (or (derived-mode-p 'outline-mode) outline-minor-mode)
      (outline-minor-mode 1))
    (my/outline-tmenu)))

;;; =========================================================================
;;; EXPAND-REGION — grow/shrink selection by semantic units
;;; Bound globally to C-= in config-keys.el.
;;; =========================================================================

(use-package expand-region
  :commands (er/expand-region er/contract-region er/mark-symbol er/mark-word))

;;; =========================================================================
;;; PUNI — structural editing (balanced deletion, slurp/barf, raise)
;;; Complements electric-pair-mode rather than replacing it: puni keeps
;;; existing pairs balanced when deleting/killing; electric-pair-mode still
;;; handles auto-inserting them (puni has no auto-pairing of its own).
;;; =========================================================================

(use-package puni
  :hook (prog-mode . puni-mode))

(use-package embrace
  :bind ("C-," . embrace-commander))

;;; =========================================================================
;;; DRAG-STUFF — move lines or regions up/down with M-up/M-down
;;; =========================================================================

(use-package drag-stuff
  :config
  (drag-stuff-global-mode 1)
  (drag-stuff-define-keys))   ; sets up M-up / M-down / M-left / M-right

;;; =========================================================================
;;; LINK-HINT — avy-style link jumping in text / help / info buffers
;;; =========================================================================

(use-package link-hint
  :bind ("C-c o l" . link-hint-open-link)
  :init
  (with-eval-after-load 'help-mode
    (keymap-set help-mode-map "o" #'link-hint-open-link))
  (with-eval-after-load 'info
    (keymap-set Info-mode-map "o" #'link-hint-open-link))
  (with-eval-after-load 'apropos
    (keymap-set apropos-mode-map "o" #'link-hint-open-link))
  (with-eval-after-load 'view
    (keymap-set view-mode-map "O" #'link-hint-open-link))
  (with-eval-after-load 'helpful
    (keymap-set helpful-mode-map "o" #'link-hint-open-link)))

;;; =========================================================================
;;; VUNDO — visual undo tree
;;; =========================================================================

(use-package vundo
  :bind ("C-x u" . vundo)
  :custom (vundo-glyph-alist vundo-unicode-symbols))

;; Increase undo limits (Doom's :emacs undo module does this).
(use-package emacs
  :ensure nil
  :custom
  (undo-limit        (* 80  1024 1024))
  (undo-strong-limit (* 120 1024 1024))
  (undo-outer-limit  (* 360 1024 1024)))

;;; =========================================================================
;;; CASUAL SUITE — transient menus for built-in modes
;;; Full replication of editor/casual custom module.
;;;
;;; `casual' is the monorepo package; all casual-* sub-packages are provided
;;; by it and must use :ensure nil.  casual-avy is a separate package.
;;; =========================================================================

(use-package casual :ensure t)

(use-package casual-calc
  :ensure nil
  :after calc
  :bind (:map calc-mode-map ("C-o" . casual-calc-tmenu)))

(use-package casual-info
  :ensure nil
  :after info
  :bind (:map Info-mode-map ("C-o" . casual-info-tmenu)))

(use-package casual-dired
  :ensure nil
  :after (dired transient)
  :bind (:map dired-mode-map ("C-o" . casual-dired-tmenu)))

(use-package casual-avy
  :ensure t
  :bind ("M-g" . my/custom-avy-tmenu)
  :config
  (defun my/custom-avy-tmenu ()
    "Custom avy transient menu extended with consult integrations."
    (interactive)
    (require 'casual-avy)
    (transient-append-suffix 'casual-avy-tmenu "M-n"
      '("E" "Error" consult-compile-error :transient nil))
    (transient-append-suffix 'casual-avy-tmenu "E"
      '("f" "Flymake Error" consult-flymake))
    (transient-append-suffix 'casual-avy-tmenu "p"
      '("o" "Outline Item" consult-outline))
    (transient-append-suffix 'casual-avy-tmenu "o"
      '("i" "Imenu Item" consult-imenu))
    (transient-append-suffix 'casual-avy-tmenu "i"
      '("j" "Resume last jump" avy-resume))
    (casual-avy-tmenu)))

(use-package casual-make
  :ensure nil
  :after make-mode
  :bind (:map makefile-mode-map ("C-o" . casual-make-tmenu)))

(use-package casual-isearch
  :ensure nil
  :bind (:map isearch-mode-map ("C-o" . casual-isearch-tmenu)))

(use-package casual-ibuffer
  :ensure nil
  :after ibuffer
  :bind (:map ibuffer-mode-map
              ("C-o" . casual-ibuffer-tmenu)
              ("F"   . casual-ibuffer-filter-tmenu)
              ("s"   . casual-ibuffer-sortby-tmenu)
              ("{"   . ibuffer-backwards-next-marked)
              ("}"   . ibuffer-forward-next-marked)
              ("["   . ibuffer-backward-filter-group)
              ("]"   . ibuffer-forward-filter-group)
              ("$"   . ibuffer-toggle-filter-group))
  :config
  (transient-define-prefix casual-ibuffer-groupby-tmenu ()
    "Casual IBuffer submenu for switching between grouping strategies."
    ["IBuffer: Group By"
     [("p" "Project" my/ibuffer-groupby-project)
      ("d" "Directory Suffix" my/ibuffer-groupby-directory-suffix)]
     [("r" "Remote Host" my/ibuffer-groupby-remote)
      ("m" "Major Mode" ibuffer-set-filter-groups-by-mode)]
     [("n" "None" ibuffer-clear-filter-groups)]]

    [:class transient-row
            (casual-lib-quit-one)
            (casual-lib-quit-all)])

  (transient-append-suffix 'casual-ibuffer-tmenu "$"
    '("G" "Group By›" casual-ibuffer-groupby-tmenu)))

(use-package casual-image
  :ensure nil
  :bind (:map image-mode-map ("C-o" . casual-image-tmenu)))

(use-package casual-bookmarks
  :ensure nil
  :after bookmark
  :bind (:map bookmark-bmenu-mode-map
              ("C-o" . casual-bookmarks-tmenu)
              ("S"   . casual-bookmarks-sortby-tmenu)
              ("J"   . bookmark-jump)))

(use-package casual-agenda
  :ensure nil
  :after org-agenda
  :bind (:map org-agenda-mode-map
              ("C-o" . casual-agenda-tmenu)
              ("M-j" . org-agenda-clock-goto)
              ("J"   . bookmark-jump)))

(use-package casual-editkit
  :ensure nil
  :bind ("C-c C-h" . casual-editkit-main-tmenu)
  :hook (rectangle-mark-mode
         . (lambda ()
             (keymap-set rectangle-mark-mode-map "C-o"
                         #'casual-editkit-rectangle-tmenu))))

(use-package casual-compile
  :ensure nil
  :after compile
  :bind (:map compilation-mode-map ("C-o" . casual-compile-tmenu))
  :config
  ;; grep-mode derives from compilation but its keymap does not inherit
  ;; compilation-mode-map, so bind there too.
  (with-eval-after-load 'grep
    (keymap-set grep-mode-map "C-o" #'casual-compile-tmenu)))

(use-package casual-eshell
  :ensure nil
  :after eshell
  :bind (:map eshell-mode-map ("C-o" . casual-eshell-tmenu)))

(use-package casual-eww
  :ensure nil
  :after eww
  :bind (:map eww-mode-map ("C-o" . casual-eww-tmenu)))

(use-package casual-help
  :ensure nil
  :after help-mode
  :bind (:map help-mode-map ("C-o" . casual-help-tmenu)))

(use-package casual-man
  :ensure nil
  :after man
  :bind (:map Man-mode-map ("C-o" . casual-man-tmenu)))

(use-package casual-re-builder
  :ensure nil
  :after re-builder
  :bind (:map reb-mode-map      ("C-o" . casual-re-builder-tmenu)
              :map reb-lisp-mode-map ("C-o" . casual-re-builder-tmenu)))

(use-package casual-ediff
  :ensure nil
  :after (casual ediff)
  :hook (ediff-keymap-setup . (lambda ()
                                (keymap-set ediff-mode-map "C-o" #'casual-ediff-tmenu)))
  :config
  (casual-ediff-install)
  :custom
  (ediff-keep-variants nil)
  (ediff-window-setup-function 'ediff-setup-windows-plain)
  (ediff-split-window-function 'split-window-horizontally))

;; Editing modes keep C-o = open-line; major-mode menus live on C-c m.
(use-package casual-elisp
  :ensure nil
  :bind (:map emacs-lisp-mode-map ("C-c m" . casual-elisp-tmenu)))

(use-package casual-org
  :ensure nil
  :after org
  :bind (:map org-mode-map ("C-c m" . casual-org-tmenu)))

;;; =========================================================================
;;; IBUFFER GROUPING — switch how `ibuffer' groups buffers on the fly
;;; via casual-ibuffer's "Group By" menu (see `casual-ibuffer-groupby-tmenu'
;;; above): by project, by directory, by remote host, or by major mode.
;;; =========================================================================
(use-package ibuffer-project
  ;; `ibuffer' draws the list before running `ibuffer-hook', so redraw
  ;; here, or the first call shows the buffers ungrouped.
  :hook (ibuffer-hook . (lambda ()
                          (setq ibuffer-filter-groups
                                (my/ibuffer--with-agents-group
                                 (ibuffer-project-generate-filter-groups)))
                          (ibuffer-update nil t))))

(defun my/ibuffer-groupby-project ()
  "Group ibuffer buffers by project, using `ibuffer-project'."
  (interactive)
  (setq ibuffer-filter-groups
        (my/ibuffer--with-agents-group (ibuffer-project-generate-filter-groups)))
  (ibuffer-update nil t))

(defun my/ibuffer--buffer-directory (buf)
  "Return the directory BUF would be grouped under, or nil."
  (with-current-buffer buf
    (if buffer-file-name
        (file-name-directory buffer-file-name)
      default-directory)))

(defun my/ibuffer--unique-dir-suffix (dir all-dirs)
  "Return the shortest trailing path of DIR that stays unique among ALL-DIRS.
Mirrors the disambiguation `uniquify-buffer-name-style' does for buffer
names, but for directories: start from just the leaf directory name and
grow the suffix leftward only as far as needed to stay distinct from
every other directory in ALL-DIRS."
  (let* ((components (nreverse (split-string (directory-file-name dir) "/" t)))
         (others (remove dir all-dirs))
         (max-n (length components))
         (n 1))
    (while (and (< n max-n)
                (seq-some (lambda (other)
                            (equal (seq-take components n)
                                   (seq-take (nreverse (split-string (directory-file-name other) "/" t)) n)))
                          others))
      (setq n (1+ n)))
    (concat (unless (= n max-n) "…/")
            (mapconcat #'identity (reverse (seq-take components n)) "/"))))

(defun my/ibuffer-groupby-directory-suffix ()
  "Group ibuffer buffers by directory, naming groups by shortest unique suffix."
  (interactive)
  (let ((dirs (seq-uniq (delq nil (mapcar #'my/ibuffer--buffer-directory (buffer-list))))))
    (setq ibuffer-filter-groups
          (my/ibuffer--with-agents-group
           (mapcar (lambda (dir)
                     (cons (my/ibuffer--unique-dir-suffix dir dirs)
                           (list (cons 'directory (concat "\\`" (regexp-quote dir) "\\'")))))
                   dirs))))
  (ibuffer-update nil t))

(defun my/ibuffer--buffer-remote-host (buf)
  "Return \"METHOD:HOST\" for BUF's TRAMP connection, or nil if BUF is local."
  (with-current-buffer buf
    (let ((file (or buffer-file-name default-directory)))
      (when (file-remote-p file)
        (format "%s:%s" (file-remote-p file 'method) (file-remote-p file 'host))))))

(defun my/ibuffer-groupby-remote ()
  "Group ibuffer buffers by TRAMP remote host, with a separate \"Local\" group."
  (interactive)
  (let ((hosts (seq-uniq (delq nil (mapcar #'my/ibuffer--buffer-remote-host (buffer-list))))))
    (setq ibuffer-filter-groups
          (my/ibuffer--with-agents-group
           (append
            (mapcar (lambda (host)
                      `(,host (predicate equal (my/ibuffer--buffer-remote-host (current-buffer)) ,host)))
                    hosts)
            '(("Local" (predicate not (my/ibuffer--buffer-remote-host (current-buffer)))))))))
  (ibuffer-update nil t))

;;; =========================================================================
;;; IBUFFER AGENTS — agent-shell buffers in one "Agents" group at the top,
;;; whichever grouping is active, plus a status column: ● busy, ! blocked
;;; (waiting on a permission or question), ✓ ready.
;;; =========================================================================

(defconst my/ibuffer-agents-group
  '("Agents" (or (derived-mode . agent-shell-mode)
                 (derived-mode . agent-shell-viewport-view-mode)
                 (derived-mode . agent-shell-viewport-edit-mode)
                 (derived-mode . agent-shell-diff-mode)))
  "Filter group collecting agent-shell chats, viewports and diffs.")

(defun my/ibuffer--with-agents-group (groups)
  "Return GROUPS with `my/ibuffer-agents-group' first.
ibuffer files each buffer under the first group that matches, so going
first keeps agent buffers out of the project and directory groups."
  (cons my/ibuffer-agents-group
        (assoc-delete-all (car my/ibuffer-agents-group) (copy-sequence groups))))

(defun my/ibuffer--agent-status (buf)
  "Return `agent-shell-status' for BUF (a shell or its viewport), or nil."
  (ignore-errors
    (with-current-buffer buf
      (let ((shell (cond ((derived-mode-p 'agent-shell-mode) buf)
                         ((derived-mode-p '(agent-shell-viewport-view-mode
                                            agent-shell-viewport-edit-mode))
                          (agent-shell-viewport--shell-buffer buf)))))
        (when (buffer-live-p shell)
          (agent-shell-status :shell-buffer shell))))))

(with-eval-after-load 'ibuffer
  (eval-when-compile (require 'ibuffer))
  (define-ibuffer-column agent-status (:name "A" :inline t)
    (pcase (my/ibuffer--agent-status buffer)
      ('busy    (propertize "●" 'face 'warning 'help-echo "Agent busy"))
      ('blocked (propertize "!" 'face 'error   'help-echo "Agent waiting for you"))
      ('ready   (propertize "✓" 'face 'success 'help-echo "Agent ready"))
      (_ " ")))
  ;; The stock formats, with the status column after the mark/flag columns
  ;; and room for 40-character names (stock: 18) before eliding with "...".
  (setq ibuffer-formats
        '((mark modified read-only locked agent-status
                " " (name 40 40 :left :elide)
                " " (size 9 -1 :right)
                " " (mode 16 16 :left :elide) " " filename-and-process)
          (mark agent-status " " (name 40 -1) " " filename))))

;; ibuffer is a snapshot, so poll once a second while an ibuffer window is
;; visible and redraw only when some agent's status changed.  The timer
;; cancels itself once no ibuffer is on screen.
(defvar my/ibuffer--agent-timer nil)
(defvar my/ibuffer--agent-last nil)

(defun my/ibuffer--agent-tick ()
  "Redraw visible ibuffer windows if any agent's status changed."
  (let ((ibufs (seq-uniq
                (seq-filter (lambda (b) (eq (buffer-local-value 'major-mode b) 'ibuffer-mode))
                            (mapcar #'window-buffer (window-list-1 nil 'nomini 'visible))))))
    (if (null ibufs)
        (progn (cancel-timer my/ibuffer--agent-timer)
               (setq my/ibuffer--agent-timer nil
                     my/ibuffer--agent-last nil))
      (let ((now (and (fboundp 'agent-shell-buffers)
                      (mapcar (lambda (b) (cons b (my/ibuffer--agent-status b)))
                              (agent-shell-buffers)))))
        (unless (equal now my/ibuffer--agent-last)
          (setq my/ibuffer--agent-last now)
          (dolist (b ibufs)
            (with-current-buffer b (ibuffer-redisplay t))))))))

(add-hook 'ibuffer-mode-hook
          (lambda ()
            (unless my/ibuffer--agent-timer
              (setq my/ibuffer--agent-timer
                    (run-with-timer 1 1 #'my/ibuffer--agent-tick)))))

(provide 'config-editor)
;;; config-editor.el ends here
