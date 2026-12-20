;; -*- lexical-binding: t; -*-

;;;; Bootstrapping Elpaca
(defvar elpaca-installer-version 0.12)
(defvar elpaca-directory (expand-file-name "elpaca/" user-emacs-directory))
(defvar elpaca-builds-directory (expand-file-name "builds/" elpaca-directory))
(defvar elpaca-sources-directory (expand-file-name "sources/" elpaca-directory))
(defvar elpaca-order '(elpaca :repo "https://github.com/progfolio/elpaca.git"
                              :ref nil :depth 1 :inherit ignore
                              :files (:defaults "elpaca-test.el" (:exclude "extensions"))
                              :build (:not elpaca-activate)))
(let* ((repo  (expand-file-name "elpaca/" elpaca-sources-directory))
       (build (expand-file-name "elpaca/" elpaca-builds-directory))
       (order (cdr elpaca-order))
       (default-directory repo))
  (add-to-list 'load-path (if (file-exists-p build) build repo))
  (unless (file-exists-p repo)
    (make-directory repo t)
    (when (<= emacs-major-version 28) (require 'subr-x))
    (condition-case-unless-debug err
        (if-let* ((buffer (pop-to-buffer-same-window "*elpaca-bootstrap*"))
                  ((zerop (apply #'call-process `("git" nil ,buffer t "clone"
                                                  ,@(when-let* ((depth (plist-get order :depth)))
                                                      (list (format "--depth=%d" depth) "--no-single-branch"))
                                                  ,(plist-get order :repo) ,repo))))
                  ((zerop (call-process "git" nil buffer t "checkout"
                                        (or (plist-get order :ref) "--"))))
                  (emacs (concat invocation-directory invocation-name))
                  ((zerop (call-process emacs nil buffer nil "-Q" "-L" "." "--batch"
                                        "--eval" "(byte-recompile-directory \".\" 0 'force)")))
                  ((require 'elpaca))
                  ((elpaca-generate-autoloads "elpaca" repo)))
            (progn (message "%s" (buffer-string)) (kill-buffer buffer))
          (error "%s" (with-current-buffer buffer (buffer-string))))
      ((error) (warn "%s" err) (delete-directory repo 'recursive))))
  (unless (require 'elpaca-autoloads nil t)
    (require 'elpaca)
    (elpaca-generate-autoloads "elpaca" repo)
    (let ((load-source-file-function nil)) (load "./elpaca-autoloads"))))
(add-hook 'after-init-hook #'elpaca-process-queues)
(elpaca `(,@elpaca-order))

;; Uncomment for systems which cannot create symlinks (windows):
;; (elpaca-no-symlink-mode)

(elpaca elpaca-use-package
  (elpaca-use-package-mode))

(elpaca-wait)

(setq use-package-always-ensure t)

;;;; Immediate no-littering
(use-package no-littering
  :ensure (:wait t)
  :demand t
  :config
  (no-littering-theme-backups)
  (let ((lock-dir (no-littering-expand-var-file-name "locks/")))
    (make-directory lock-dir t)
    (setq lock-file-name-transforms `((".*" ,lock-dir t))))
  ;; Keep TRAMP files out of local lock and backup directories.
  (setq remote-file-name-inhibit-locks t)
  (with-eval-after-load 'tramp
    (add-to-list 'backup-directory-alist (cons tramp-file-name-regexp nil)))
  (setq custom-file (no-littering-expand-etc-file-name "custom.el")))

(defvar my/fish-shell "/opt/local/bin/fish"
  "Fish executable used for macOS environment import and Ghostel.")

;; macOS input
(when (eq system-type 'darwin)
  (setq ns-right-option-modifier 'super
        ns-right-control-modifier 'alt))

(use-package exec-path-from-shell
  :if (eq system-type 'darwin)
  :demand t
  :custom
  (exec-path-from-shell-shell-name my/fish-shell)
  (exec-path-from-shell-arguments '("-l"))
  (exec-path-from-shell-variables
   '("PATH" "MANPATH" "LANG" "LC_ALL"
     "SSH_AUTH_SOCK" "JAVA_HOME" "JJ_CONFIG"
     ;; Uncomment as needed for `agent-shell':
     ;; "OPENAI_API_KEY" "ANTHROPIC_API_KEY"
     ))
  :config
  (exec-path-from-shell-initialize))

;;;; Completion & Menu Packages

(use-package vertico
  ;; :custom
  ;; (vertico-scroll-margin 0) ;; Different scroll margin
  ;; (vertico-count 20) ;; Show more candidates
  ;; (vertico-resize t) ;; Grow and shrink the Vertico minibuffer
  ;; (vertico-cycle t) ;; Enable cycling for `vertico-next/previous'
  :init
  (vertico-mode)
  :custom
  (vertico-count 15)
  (vertico-resize t)
  (vertico-cycle t)
  :config
  (vertico-multiform-mode)
  (add-to-list 'vertico-multiform-categories '(embark-keybinding grid))
  (add-to-list 'vertico-multiform-categories
               '(jinx grid (vertico-grid-annotate . 20))))

;; Persist history over Emacs restarts. Vertico sorts by history position.
(use-package savehist
  :ensure nil
  :custom
  (savehist-additional-variables '(corfu-history))
  :init
  (savehist-mode 1))

(defun my/enable-corfu-once ()
  "Enable Corfu global modes on first file, insert mode, or minibuffer."
  (remove-hook 'meow-insert-enter-hook #'my/enable-corfu-once)
  (remove-hook 'find-file-hook #'my/enable-corfu-once)
  (remove-hook 'minibuffer-setup-hook #'my/enable-corfu-once)
  (global-corfu-mode 1)
  (corfu-history-mode 1)
  (corfu-popupinfo-mode 1))

(use-package corfu
  :defer t
  :custom
  (corfu-cycle t)
  (corfu-popupinfo-delay '(0.5 . 0.2))
  :bind
  (("A-SPC" . completion-at-point)
   ("C-c SPC" . completion-at-point)
   :map corfu-map
   ("SPC" . corfu-insert-separator))
  :hook
  (meow-insert-exit . corfu-quit)
  :init
  (setq tab-always-indent 'complete)
  (add-hook 'meow-insert-enter-hook #'my/enable-corfu-once)
  (add-hook 'find-file-hook #'my/enable-corfu-once)
  (add-hook 'minibuffer-setup-hook #'my/enable-corfu-once)
  (with-eval-after-load 'corfu-popupinfo
    (keymap-set corfu-popupinfo-map "M-d" #'corfu-popupinfo-toggle)
    (keymap-set corfu-popupinfo-map "M-p" #'corfu-popupinfo-scroll-down)
    (keymap-set corfu-popupinfo-map "M-n" #'corfu-popupinfo-scroll-up)))

;; Remembers cursor position in closed files
(use-package saveplace
  :ensure nil
  :init
  (save-place-mode 1))

(use-package recentf
  :ensure nil
  :demand t
  :custom
  (recentf-max-saved-items 200)
  (recentf-auto-cleanup 'never)
  :config
  (add-to-list 'recentf-exclude
               (recentf-expand-file-name no-littering-var-directory))
  (add-to-list 'recentf-exclude
               (recentf-expand-file-name no-littering-etc-directory))
  (recentf-mode 1))

(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides
   '((file (styles basic partial-completion))
     (eglot-capf (styles orderless)))))

;; https://kristofferbalintona.me/posts/202203130102/
;; https://www.youtube.com/watch?v=Vx0bSKF4y78&t=768s
(use-package cape
  :bind ("C-c c" . cape-prefix-map)
  :init
  (add-hook 'completion-at-point-functions #'cape-file -10)
  (add-hook 'completion-at-point-functions #'cape-keyword 90)
  (add-hook 'completion-at-point-functions #'cape-dabbrev 91))

(use-package marginalia
  ;; Bind `marginalia-cycle' locally in the minibuffer.  To make the binding
  ;; available in the *Completions* buffer, add it to the
  ;; `completion-list-mode-map'.
  :init
  (marginalia-mode))

;; https://karthinks.com/software/fifteen-ways-to-use-embark/
;; https://github.com/oantolin/embark/
(use-package embark
  :bind
  (("s-;" . embark-act)
   ("s-m" . embark-dwim))
  :init
  (setq prefix-help-command #'embark-prefix-help-command)
  :config
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none)))))

(defun my/xref-edit-restore-meow-motion (&rest _)
  "Restore Meow `motion' state after exiting `xref-edit-mode'."
  (when (bound-and-true-p meow-mode)
    (meow--switch-state 'motion)))

(use-package xref
  :ensure nil
  :defer t
  :config
  (advice-add #'xref-edit-save-changes :after #'my/xref-edit-restore-meow-motion))

(use-package consult
  :bind
  (([remap switch-to-buffer]              . consult-buffer)
   ([remap switch-to-buffer-other-window] . consult-buffer-other-window)
   ([remap switch-to-buffer-other-frame]  . consult-buffer-other-frame)
   ([remap project-switch-to-buffer]      . consult-project-buffer)
   ([remap bookmark-jump]                 . consult-bookmark)
   ([remap yank-pop]                      . consult-yank-pop)
   ([remap goto-line]                     . consult-goto-line)
   ([remap imenu]                         . consult-imenu))
  :init
  (advice-add #'register-preview :override #'consult-register-window)
  (setq register-preview-delay 0.5
        xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)
  :config
  (setq consult-narrow-key "<")
  (consult-customize
   consult-theme :preview-key '(:debounce 0.2 any)
   consult-ripgrep consult-git-grep consult-grep consult-man
   consult-bookmark consult-recent-file consult-xref
   consult-source-bookmark consult-source-file-register
   consult-source-recent-file consult-source-project-recent-file
   :preview-key '(:debounce 0.4 any)))

(use-package embark-consult
  :after (embark consult)
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))


;; TODO integrate Emacs into Window Buffer

;;;; Development

;; Essential to have a REPL MCP for long time horizon LISP dev:
;; https://github.com/bhauman/clojure-mcp

(use-package agent-shell
  :commands agent-shell
  :config
  (setq agent-shell-openai-authentication
        (agent-shell-openai-make-authentication :login t)
        agent-shell-preferred-agent-config
        (agent-shell-openai-make-codex-config)))

(use-package rainbow-delimiters
  :hook ((prog-mode . rainbow-delimiters-mode)))

(use-package eldoc
  :ensure nil
  :custom
  (eldoc-idle-delay 0.3)
  ;; Show at most one echo-area line; s-h opens full documentation.
  (eldoc-echo-area-use-multiline-p nil)
  (eldoc-echo-area-display-truncation-message nil)
  :init
  (global-eldoc-mode 1))

(use-package eldoc-box
  :commands eldoc-box-help-at-point
  :bind ("s-h" . eldoc-box-help-at-point))

;; Terminal

(defun my/ghostel-setup ()
  "Disable Meow and `global-hl-line-mode' locally inside Ghostel buffers."
  (when (fboundp 'meow-mode)
    (meow-mode -1))
  (setq-local global-hl-line-mode nil))

(use-package ghostel
  :commands (ghostel ghostel-status-next)
  :hook (ghostel-mode . my/ghostel-setup)
  :custom
  (ghostel-shell (if (eq system-type 'darwin)
                     my/fish-shell
                   (list my/fish-shell "--login" "--interactive")))
  (ghostel-detect-password-prompts nil)
  (ghostel-enable-osc52 t)
  :bind
  (:map ghostel-semi-char-mode-map
   ("s-v" . ghostel-yank)
   :map ghostel-char-mode-map
   ("s-v" . ghostel-yank))
  :config
  (ghostel-status-indicator-mode 1))

(use-package ghostel-project
  :ensure nil
  :defer t
  :init
  (with-eval-after-load 'project
    (keymap-set project-prefix-map "M" #'ghostel-project-list-buffers)
    (add-to-list 'project-switch-commands
                 '(ghostel-project-list-buffers "Ghostel buffers") t)))

(use-package consult-ghostel
  :ensure (:host github :repo "dakra/ghostel"
           :files ("extensions/consult-ghostel/consult-ghostel.el"))
  :commands (consult-ghostel consult-ghostel-project consult-ghostel-status)
  :bind (("C-x m" . consult-ghostel))
  :init
  (with-eval-after-load 'project
    (keymap-set project-prefix-map "m" #'consult-ghostel-project)
    (add-to-list 'project-switch-commands
                 '(consult-ghostel-project "Ghostel") t))
  (with-eval-after-load 'ghostel
    (with-eval-after-load 'consult
      (require 'consult-ghostel)))
  :config
  (consult-ghostel-mode 1))

;; Clojure

(use-package clojure-mode :defer t)

(use-package cider
  :defer t
  :custom
  (cider-repl-display-help-banner nil)
  (cider-repl-pop-to-buffer-on-connect nil)
  (cider-save-file-on-load t)
  (cider-use-overlays t)
  (cider-overlays-use-font-lock t))


;;;; Version Control using Jujutsu

(use-package magit
  :commands (magit-status magit-dispatch))

;; https://blog.alarsyo.net/posts/2025/02/on-jujutsu-and-magit/#know-more-about-jj
(use-package majutsu
  :ensure (:host github :repo "0WD0/majutsu")
  :commands (majutsu
             majutsu-log
             majutsu-dispatch
             majutsu-diff
             majutsu-ediff)
  :init
  (with-eval-after-load 'project
    (keymap-set project-prefix-map "j" #'majutsu)
    (add-to-list 'project-switch-commands
                 '(majutsu "Majutsu") t)))

(use-package vc
  :ensure nil
  :defer t
  :custom
  (vc-allow-async-diff t)
  (vc-async-checkin t))

(use-package vc-jj
  :defer t)

(use-package diff-mode
  :ensure nil
  :defer t
  :custom
  (diff-font-lock-syntax 'hunk-also)
  (diff-refine 'navigation))

(defun my/diff-hl-update ()
  "Refresh `diff-hl' indicators in the current buffer."
  (interactive)
  (diff-hl-update))

(defun my/diff-hl-refresh-visible-buffers ()
  "Refresh `diff-hl' in visible file-visiting buffers after Majutsu updates."
  (dolist (win (window-list nil 'no-minibuf))
    (with-current-buffer (window-buffer win)
      (when (and (bound-and-true-p diff-hl-mode)
                 buffer-file-name)
        (diff-hl-update)))))

(defun my/enable-diff-hl-once ()
  "Enable `global-diff-hl-mode' on the first visited file."
  (remove-hook 'find-file-hook #'my/enable-diff-hl-once)
  (global-diff-hl-mode 1))

(use-package diff-hl
  :defer t
  :init
  (add-hook 'find-file-hook #'my/enable-diff-hl-once)
  :hook
  ((magit-post-refresh . diff-hl-magit-post-refresh)
   (majutsu-refresh-buffer . my/diff-hl-refresh-visible-buffers))
  :custom
  (diff-hl-disable-on-remote t)
  :config
  (diff-hl-flydiff-mode 1))

(use-package flymake
  :ensure nil
  :bind
  (:map flymake-mode-map
   ("M-n" . flymake-goto-next-error)
   ("M-p" . flymake-goto-prev-error))
  :custom
  (flymake-show-diagnostics-at-end-of-line 'short))

;; Janet
(use-package janet-mode
  :mode "\\.janet\\'")

;; GLSL
(use-package glsl-mode
  :mode ("\\.glsl\\'" "\\.vert\\'" "\\.frag\\'"))

;; Markdown & Project Notes
(defun my/markdown-eglot-ensure ()
  "Start Eglot (`marksman') for local Markdown files inside a project."
  (when (and buffer-file-name
             (not (file-remote-p buffer-file-name))
             (executable-find "marksman")
             (project-current))
    (eglot-ensure)))

(use-package eglot
  :ensure nil
  :hook (markdown-mode . my/markdown-eglot-ensure)
  :custom
  (eglot-autoshutdown t))

(use-package markdown-mode
  :mode ("\\.md\\'" . gfm-mode)
  :hook (markdown-mode . visual-fill-column-mode)
  :custom
  (markdown-header-scaling t)
  (markdown-fontify-code-blocks-natively t)
  (markdown-fontify-whole-heading-line t)
  (markdown-hide-urls t)
  (markdown-url-compose-char ?…)
  (markdown-enable-wiki-links t)
  (markdown-wiki-link-alias-first nil)
  (markdown-wiki-link-search-type '(sub-directories))
  (markdown-wiki-link-fontify-missing t)
  (markdown-max-image-size '(600 . 400))
  :config
  (setq markdown-command
        (or (executable-find "pandoc")
            (executable-find "markdown_py-3.14")
            (and (file-executable-p "/opt/local/bin/markdown_py-3.14")
                 "/opt/local/bin/markdown_py-3.14")
            "markdown")))

(use-package my-notes
  :ensure nil
  :load-path "lisp"
  :commands (my-notes-find
             my-notes-insert-link
             my-notes-ripgrep
             my-notes-backlinks
             my-notes-setup)
  :hook (markdown-mode . my-notes-setup)
  :init
  (with-eval-after-load 'project
    (keymap-set project-prefix-map "n" #'my-notes-find)
    (keymap-set project-prefix-map "N" #'my-notes-ripgrep)
    (add-to-list 'project-switch-commands
                 '(my-notes-find "Notes") t)
    (add-to-list 'project-switch-commands
                 '(my-notes-ripgrep "Search notes") t))
  (with-eval-after-load 'consult
    (consult-customize
     my-notes-find my-notes-insert-link
     :preview-key '(:debounce 0.25 any))))

(use-package visual-fill-column
  :defer t
  :custom
  (visual-fill-column-width 90)
  (visual-fill-column-center-text t))

(use-package jinx
  :hook (markdown-mode . jinx-mode)
  :bind
  (:map jinx-mode-map
   ([remap ispell-word] . jinx-correct)
   ("C-M-$"             . jinx-languages)
   ("M-n"               . jinx-next)
   ("M-p"               . jinx-previous)))

;; Avy
(defun my/avy-goto-delimiter ()
  (interactive)
  (avy-jump "[][(){}\"]"))

(use-package avy
  :bind
  (("s-a" . avy-goto-char-timer)
   ("s-s" . my/avy-goto-delimiter)
   :map isearch-mode-map
   ("C-'" . avy-isearch))
  :custom
  (avy-timeout-seconds 0.8))

;; Helpful
(use-package helpful
  :commands (helpful-at-point)
  :bind
  (([remap describe-function] . helpful-callable)
   ([remap describe-variable] . helpful-variable)
   ([remap describe-key]      . helpful-key)
   ([remap describe-command]  . helpful-command)
   ("C-h C-d"                 . helpful-at-point)))

;; Treesit

(use-package treesit
  :ensure nil
  :init
  ;; MacPorts CLI Emacs does not search `/opt/local/lib' by default, unlike `Emacs.app'.
  (when (and (eq system-type 'darwin)
             (file-directory-p "/opt/local/lib"))
    (add-to-list 'treesit-extra-load-path "/opt/local/lib"))
  :custom
  ;; Pick only the non-Lisp modes you actually edit:
  (treesit-enabled-modes
   '(bash-ts-mode json-ts-mode yaml-ts-mode toml-ts-mode python-ts-mode)))

;;;; Keybinds

;; Paren Matching

(use-package elec-pair
  :ensure nil
  :hook ((prog-mode . electric-pair-local-mode)
         (text-mode . electric-pair-local-mode))
  :custom
  ;; Prevents auto-pairing a quote/paren immediately before a word character.
  (electric-pair-inhibit-predicate #'electric-pair-conservative-inhibit))

;;;; Structural Editing

(defvar my/symex-lisp-modes
  '(fennel-mode arc-mode lisp-mode slime-repl-mode sly-mrepl-mode
    clojure-mode clojurescript-mode clojurec-mode
    scheme-mode racket-mode racket-repl-mode
    lisp-interaction-mode emacs-lisp-mode inferior-emacs-lisp-mode
    janet-mode)
  "Fallback list of Lisp major modes supported by Symex before `symex-core' loads.")

(defun my/symex-supported-p ()
  "Entry policy: allow Symex in configured Lisp modes or buffers with a parser.
Note that an embedded Tree-sitter parser may cover only part of a buffer."
  (or (derived-mode-p (or (bound-and-true-p symex-lisp-modes)
                          my/symex-lisp-modes))
      (and (fboundp 'treesit-parser-list)
           (treesit-parser-list))))

(defun my/symex-enter (&optional force)
  "Enter Symex mode according to `my/symex-supported-p'.
With prefix argument FORCE, bypass the guard without adding a parser."
  (interactive "P")
  (if (or force (my/symex-supported-p))
      (progn
        (require 'symex)
        (require 'symex-ide)
        (symex-mode-interface))
    (user-error "Symex is not configured for %s (use C-u to force)" major-mode)))

;; Uses Right-Control + `;' (preserves `s-;' for `embark-act').
(keymap-global-set "A-;" #'my/symex-enter)

(defun my/hide-minor-mode-lighter (mode)
  "Hide MODE's lighter in the mode line."
  (when-let* ((entry (assq mode minor-mode-alist)))
    (setcdr entry (list ""))))

(use-package symex-core
  :defer t
  :ensure (:host github :repo "drym-org/symex.el"
           :files ("symex-core/symex*.el"))
  :config
  (add-to-list 'symex-lisp-modes 'janet-mode)
  (my/hide-minor-mode-lighter 'symex-core-mode))

(use-package symex
  :defer t
  :ensure (:host github :repo "drym-org/symex.el"
           :files ("symex/symex*.el" "symex/doc/*.texi" "symex/doc/figures"))
  :custom
  ;; Avoid setting `scroll-margin' > 0, which conflicts with `ultra-scroll'.
  (symex-refocus-p nil)
  :config
  (symex-mode 1)
  (my/hide-minor-mode-lighter 'symex-mode)
  (my/hide-minor-mode-lighter 'lithium-mode)
  ;; Prevent unbound printable keys from inserting text while Meow is paused.
  (keymap-set symex-editing-mode-map "<remap> <self-insert-command>" #'ignore))

(use-package symex-ide
  :defer t
  :ensure (:host github :repo "drym-org/symex.el"
           :files ("symex-ide/symex*.el"))
  :config
  (symex-ide-mode 1)
  (my/hide-minor-mode-lighter 'symex-ide-mode)
  ;; Preserve global `s-;' (`embark-act'); `e' already runs `symex-evaluate'.
  (keymap-unset symex-editing-mode-map "s-;" t))

;;;; Meow <-> Symex Bridge

(defvar my/symex-insert-commands
  '(symex-change
    symex-change-remaining
    kill-region ; `symex-change' and `symex-change-remaining' set `this-command' to `kill-region'.
    symex-replace
    symex-open-line-after
    symex-open-line-before
    symex-append-after
    symex-append-at-end
    symex-insert-at-beginning
    symex-insert-before
    symex-wrap
    symex-wrap-and-append
    symex-enter-lower)
  "Symex exit commands that should land in Meow Insert.")

(defvar-local my/symex--prior-meow-state nil
  "Meow state to restore when exiting Symex, or nil if Meow was inactive.")

(defun my/symex-on-enter ()
  "Pause Meow while `symex-editing-mode' is active."
  (if (bound-and-true-p meow-mode)
      (progn
        (let ((state (meow--current-state)))
          (setq my/symex--prior-meow-state
                (if (memq state '(normal insert motion)) state 'normal)))
        (meow-mode -1)
        (meow-update-display))
    (setq my/symex--prior-meow-state nil)))

(defun my/symex-on-exit ()
  "Restore Meow after `symex-editing-mode' exits."
  (when-let* ((prior my/symex--prior-meow-state))
    (setq my/symex--prior-meow-state nil)
    (meow-mode 1)
    ;; Use `meow--switch-state' rather than calling `meow-*-mode' directly:
    ;; `(meow-mode 1)' already enables the buffer's default state, and
    ;; re-invoking an active Meow state mode causes it to disable itself.
    (meow--switch-state
     (if (memq this-command my/symex-insert-commands)
         'insert
       prior))))

(with-eval-after-load 'symex
  (add-hook 'symex-editing-mode-post-entry-hook #'my/symex-on-enter)
  (add-hook 'symex-editing-mode-post-exit-hook #'my/symex-on-exit))

;;;; Symex Help (Meow-style echo-area popup)

(defun my/symex-help--sections ()
  "Return grouped Symex keybinding sections for the current `symex-orientation'."
  (let ((inverted (eq (bound-and-true-p symex-orientation) 'inverted)))
    `(("Move / Tree"
       ("h / l"   . "prev / next")
       ("j / k"   . ,(if inverted "in / out" "out / in"))
       ("f / b"   . "traverse fwd/back")
       ("F / B"   . "skip fwd / back")
       ("{ / }"   . "leap back / fwd")
       ("0 / $"   . "first / last")
       ("C-j/C-k" . ,(if inverted "climb / descend" "descend / climb"))
       ("M-j/M-k" . ,(if inverted "deepest / root" "root / deepest")))
      ("Insert (exits -> Insert)"
       ("i / I"   . "insert in / before")
       ("a / A"   . "append in / after")
       ("o / O"   . "open below / above")
       ("c / C"   . "change / rest")
       ("s"       . "replace")
       ("w / W"   . "wrap+ins / wrap+app")
       ("RET"     . "enter Insert")
       ("ESC"     . "exit to Meow"))
      ("Structure"
       ("x / X/D" . "del / back / rest")
       ("y / Y"   . "yank / rest")
       ("p / P"   . "paste after / bef")
       ("H / L"   . "shift back / fwd")
       ("C-(/C-)" . "capture back / fwd")
       ("C-{/C-}" . "emit back / fwd")
       ("K / -"   . "raise / splice")
       ("| / &"   . "split / join")
       ("z / Z"   . "swallow / tail")
       ("( / ["   . "create () / []")
       (") / ]"   . "wrap () / []")
       ("S"       . "change delimiter"))
      ("Format / Eval / Misc"
       ("= / TAB" . "tidy (C-= rest)")
       ("> / C->" . "ins / app newline")
       ("J / <"   . "join lines / back")
       ("M-</M->" . "collapse / unfurl")
       ("; / M-;" . "comment / rest")
       ("` / C-`" . "quote / unquote")
       ("e / E/d" . "eval / rest / def")
       ("C-; / T" . "eval+print / thunk")
       ("r / R"   . "repl / run")
       ("C-?"     . "doc at point")
       (". / C-." . "repeat / pop")
       ("?"       . "dismiss")))))

(defun my/symex-help--format-group (cols)
  "Format COLS (a list of sections) side-by-side in Meow's popup style."
  (let* ((key-w 7)
         (col-w 29)
         (arrow (propertize " → " 'face 'font-lock-comment-face))
         (max-rows (apply #'max (mapcar (lambda (c) (length (cdr c))) cols)))
         (fmt-cell
          (lambda (entry)
            (if entry
                (let* ((k (propertize (format (format "%%%ds" key-w) (car entry))
                                      'face 'font-lock-constant-face))
                       (d (propertize (cdr entry)
                                      'face 'font-lock-function-name-face)))
                  (truncate-string-to-width (concat k arrow d) col-w 0 ?\s))
              (make-string col-w ?\s)))))
    (concat
     (mapconcat
      (lambda (c)
        (propertize (truncate-string-to-width (car c) col-w 0 ?\s)
                    'face '(bold font-lock-keyword-face)))
      cols "  ")
     "\n"
     (mapconcat
      (lambda (row)
        (mapconcat (lambda (c) (funcall fmt-cell (nth row (cdr c))))
                   cols "  "))
      (number-sequence 0 (1- max-rows))
      "\n"))))

(defun my/symex-help--format ()
  "Build the Meow-style Symex echo-area table sized to `frame-width'."
  (let* ((sections (my/symex-help--sections))
         (groups (if (>= (frame-width) 122)
                     (list sections)
                   (list (list (nth 0 sections) (nth 1 sections))
                         (nthcdr 2 sections)))))
    (concat (mapconcat #'my/symex-help--format-group groups "\n\n")
            "\n"
            (propertize "Symex (? or C-g to dismiss): " 'face 'minibuffer-prompt))))

(defun my/symex-help ()
  "Show a Meow-style echo-area menu of Symex keys; press any key to run it."
  (interactive)
  (let* ((message-log-max nil)
         (max-mini-window-height 1.0)
         (resize-mini-windows t)
         (echo-keystrokes 0)
         (saved-prefix current-prefix-arg)
         (keys (read-key-sequence-vector (my/symex-help--format))))
    (unless (member keys '([??] [?\C-g]))
      (setq prefix-arg saved-prefix
            unread-command-events
            (append (listify-key-sequence keys) unread-command-events)))))

(with-eval-after-load 'symex
  (keymap-set symex-editing-mode-map "?" #'my/symex-help))

;; Wrapping (built-in `insert-pair' / `delete-pair')

(setq delete-pair-blink-delay 0)
(add-to-list 'insert-pair-alist '(?\` ?\`))

(defvar-keymap my/wrap-map
  :doc "Wrap region or N sexps via `insert-pair', or unwrap via `delete-pair'."
  :prefix 'my/wrap-map
  "("  #'insert-pair
  "["  #'insert-pair
  "{"  #'insert-pair
  "<"  #'insert-pair
  "\"" #'insert-pair
  "'"  #'insert-pair
  "`"  #'insert-pair
  "u"  #'delete-pair)

(keymap-global-set "C-c w" 'my/wrap-map)

;; Cider Helper Function
(defun my/cider-clear-repl ()
  "Clear the associated REPL, including when invoked from Clojure source."
  (interactive)
  (require 'cider)
  (cider-find-and-clear-repl-output t))

;; Meow Leader Prefix Keymaps
(defvar-keymap my/leader-active-buffer-map
  :prefix 'my/leader-active-buffer-map
  "s" #'replace-string
  "w" #'delete-trailing-whitespace
  "i" #'indent-region)

(defvar-keymap my/leader-eglot-map
  :prefix 'my/leader-eglot-map
  "s" #'eglot
  "q" #'eglot-shutdown
  "a" #'eglot-code-actions
  "r" #'eglot-rename
  "f" #'eglot-format-buffer
  "d" #'consult-flymake
  "D" #'flymake-show-project-diagnostics)

(defvar-keymap my/leader-cider-map
  :prefix 'my/leader-cider-map
  ;; connection/session
  "j" #'cider-jack-in
  "J" #'cider-jack-in-cljs
  "c" #'cider-connect-clj
  "C" #'cider-connect-cljs
  "q" #'cider-quit
  "r" #'cider-restart
  "s" #'sesman-browser
  ;; eval/load
  "e" #'cider-eval-defun-at-point
  "E" #'cider-eval-last-sexp
  "b" #'cider-eval-buffer
  "l" #'cider-load-buffer
  "R" #'cider-eval-region
  "p" #'cider-pprint-eval-defun-at-point
  "i" #'cider-inspect-last-result
  ;; repl
  "z" #'cider-switch-to-repl-buffer
  "Z" #'cider-switch-to-last-clojure-buffer
  "x" #'my/cider-clear-repl
  "n" #'cider-repl-set-ns
  ;; navigation/docs
  "." #'cider-find-var
  "," #'cider-pop-back
  "d" #'cider-doc
  "D" #'cider-clojuredocs
  "a" #'cider-apropos
  ;; tests/debug
  "t" #'cider-test-run-test
  "T" #'cider-test-run-ns-tests
  "P" #'cider-test-run-project-tests
  "F" #'cider-test-rerun-failed-tests
  "g" #'cider-debug-defun-at-point
  ;; refresh/format
  "u" #'cider-ns-refresh
  "f" #'cider-format-buffer)

(defvar-keymap my/leader-hunks-map
  :prefix 'my/leader-hunks-map
  "n" #'diff-hl-next-hunk
  "p" #'diff-hl-previous-hunk
  "h" #'diff-hl-show-hunk
  "r" #'diff-hl-revert-hunk
  "u" #'my/diff-hl-update)

(defvar-keymap my/leader-dev-map
  :prefix 'my/leader-dev-map
  "i" #'consult-imenu
  "o" #'consult-outline
  "j" #'majutsu
  "J" #'majutsu-log
  "d" #'vc-diff           ; current file diff via vc-jj (async)
  "D" #'vc-root-diff      ; full workspace diff via vc-jj (async)
  "E" #'majutsu-ediff     ; 2/3-way visual diff & conflict resolution
  "a" #'vc-annotate       ; blame via vc-jj
  "B" #'difftastic-buffers
  "h" 'my/leader-hunks-map
  "e" 'my/leader-eglot-map
  "c" 'my/leader-cider-map)

(defvar-keymap my/leader-files-map
  :prefix 'my/leader-files-map
  "f" #'find-file
  "r" #'consult-recent-file
  "c" #'cape-file
  "R" #'rename-visited-file
  "d" #'dired-jump
  "X" #'delete-file
  "s" #'save-buffer)

(defvar-keymap my/leader-buffers-map
  :prefix 'my/leader-buffers-map
  "b" #'consult-buffer
  "h" #'my-home
  "X" #'kill-buffer
  "R" #'revert-buffer
  "s" #'scratch-buffer
  "i" #'ibuffer)

(defvar-keymap my/leader-windows-map
  :prefix 'my/leader-windows-map
  "h" #'windmove-left
  "j" #'windmove-down
  "k" #'windmove-up
  "l" #'windmove-right
  "v" #'split-window-right
  "s" #'split-window-below
  "X" #'delete-window
  "O" #'delete-other-windows
  "=" #'balance-windows
  "t" #'window-layout-transpose
  "u" #'winner-undo
  "r" #'winner-redo
  "w" #'consult-buffer-other-window
  "f" #'consult-buffer-other-frame)

(defvar-keymap my/leader-tools-map
  :prefix 'my/leader-tools-map
  "t" #'consult-ghostel
  "p" #'ghostel-project-new
  "a" #'consult-ghostel-project
  "s" #'consult-ghostel-status
  "n" #'ghostel-status-next)

(defvar-keymap my/leader-project-map
  :prefix 'my/leader-project-map
  "h" #'my-home
  "p" #'project-switch-project
  "f" #'project-find-file
  "n" #'my-notes-find
  "N" #'my-notes-ripgrep
  "d" #'project-dired
  "j" #'majutsu
  "t" #'ghostel-project-new
  "b" #'consult-project-buffer)

(defvar-keymap my/leader-notes-map
  :prefix 'my/leader-notes-map
  "f" #'my-notes-find
  "s" #'my-notes-ripgrep
  "l" #'my-notes-insert-link
  "o" #'markdown-follow-thing-at-point
  "b" #'my-notes-backlinks
  "x" #'markdown-toggle-gfm-checkbox
  "d" #'markdown-do
  "u" #'markdown-toggle-url-hiding
  "m" #'markdown-toggle-markup-hiding
  "i" #'markdown-toggle-inline-images)

(defvar-keymap my/leader-search-map
  :prefix 'my/leader-search-map
  "s" #'consult-ripgrep
  "l" #'consult-line
  "L" #'consult-line-multi
  "d" #'xref-find-definitions
  "r" #'xref-find-references
  "b" #'xref-go-back)

(defvar-keymap my/leader-narrow-map
  :prefix 'my/leader-narrow-map
  "r" #'narrow-to-region
  "f" #'narrow-to-defun
  "w" #'widen)

(defvar-keymap my/leader-help-map
  :prefix 'my/leader-help-map
  "h" #'helpful-at-point
  "k" #'embark-bindings)

(defun my/meow-describe-keymap-format-narrow (orig-fn pairs &optional width)
  "Fall back to 1 column when `meow--describe-keymap-format' is too narrow."
  (let ((res (funcall orig-fn pairs width)))
    (if (and pairs
             (stringp res)
             (> (length res) 0)
             (eq (get-text-property 0 'face res) 'meow-keypad-cannot-display))
        (let* ((fw (or width (frame-width)))
               (key-w (seq-max (mapcar (lambda (it) (string-width (car it))) pairs)))
               ;; 3 for " → ", 1 margin to avoid echo-area line wrap
               (avail (- fw key-w 4)))
          (if (<= avail 1)
              res
            (mapconcat
             (lambda (it)
               (let* ((key (car it))
                      (def (cdr it))
                      (pad (make-string (max 0 (- key-w (string-width key))) ?\s))
                      (def (if (> (string-width def) avail)
                               (truncate-string-to-width
                                def avail nil nil
                                (propertize "…" 'face (get-text-property 0 'face def)))
                             def)))
                 (format "%s%s%s%s"
                         pad
                         key
                         (propertize " → " 'face 'font-lock-comment-face)
                         def)))
             pairs
             "\n")))
      res)))

;; https://github.com/meow-edit/meow/blob/master/COMMANDS.org
(use-package meow
  :config
  (advice-add #'meow--describe-keymap-format :around
              #'my/meow-describe-keymap-format-narrow)
  (defun meow-setup ()
    (meow-leader-define-key
     '("a" . my/leader-active-buffer-map)
     '("d" . my/leader-dev-map)
     '("f" . my/leader-files-map)
     '("b" . my/leader-buffers-map)
     '("w" . my/leader-windows-map)
     '("t" . my/leader-tools-map)
     '("p" . my/leader-project-map)
     '("k" . my/leader-notes-map)
     '("s" . my/leader-search-map)
     '("n" . my/leader-narrow-map)
     '("?" . my/leader-help-map)
     '("j" . "H-j")
     ;; Use SPC (0-9) for digit arguments.
     '("1" . meow-digit-argument)
     '("2" . meow-digit-argument)
     '("3" . meow-digit-argument)
     '("4" . meow-digit-argument)
     '("5" . meow-digit-argument)
     '("6" . meow-digit-argument)
     '("7" . meow-digit-argument)
     '("8" . meow-digit-argument)
     '("9" . meow-digit-argument)
     '("0" . meow-digit-argument)
     '("/" . meow-keypad-describe-key))
    (meow-motion-define-key
     '("<escape>" . ignore)
     '("j" . meow-next)
     '("k" . meow-prev))
    (meow-normal-define-key
     '("0" . meow-expand-0)
     '("9" . meow-expand-9)
     '("8" . meow-expand-8)
     '("7" . meow-expand-7)
     '("6" . meow-expand-6)
     '("5" . meow-expand-5)
     '("4" . meow-expand-4)
     '("3" . meow-expand-3)
     '("2" . meow-expand-2)
     '("1" . meow-expand-1)
     ;; Moving Around
     '("h" . meow-left)
     '("H" . meow-left-expand)
     '("j" . meow-next)
     '("J" . meow-next-expand)
     '("k" . meow-prev)
     '("K" . meow-prev-expand)
     '("l" . meow-right)
     '("L" . meow-right-expand)
     ;; Symex
     '("t" . my/symex-enter)
     ;; Traversal
     '("b" . meow-back-word)
     '("B" . meow-back-symbol)
     '("e" . meow-next-word)
     '("E" . meow-next-symbol)
     '("f" . meow-find)
     '("F" . meow-visit)
     '("n" . meow-search)
     ;; Negate & Reverse
     '("R" . negative-argument)
     '("r" . meow-reverse)
     ;; Making Regions
     '("," . meow-inner-of-thing)
     '("." . meow-bounds-of-thing)
     '("[" . meow-beginning-of-thing)
     '("]" . meow-end-of-thing)
     '("m" . meow-join)
     '("o" . meow-block)
     '("O" . meow-to-block)
     '("g" . meow-cancel-selection)
     '("G" . meow-grab)
     '("p" . meow-yank)
     '("P" . consult-yank-pop)
     '("y" . meow-save)
     '("Y" . meow-sync-grab)
     '("z" . meow-pop-selection)
     '("U" . meow-undo-in-selection)
     ;; Add & Subtract
     '("a" . meow-append)
     '("A" . meow-open-below)
     '("i" . meow-insert)
     '("I" . meow-open-above)
     '("d" . meow-delete)
     '("D" . meow-backward-delete)
     ;; Other
     '("Q" . meow-quit)
     '(";" . comment-dwim)
     '("c" . meow-change)
     '("C" . meow-replace)
     '("/" . meow-last-buffer)
     '("s" . my/wrap-map)
     '("v" . meow-kill)
     '("u" . meow-undo)
     '("w" . meow-mark-word)
     '("W" . meow-mark-symbol)
     '("x" . meow-line)
     '("X" . meow-goto-line)
     '("'" . repeat)
     '("<escape>" . ignore)))
  (meow-setup)
  (meow-global-mode 1)
  :custom
  (meow-use-clipboard t))

;;;; UI

(use-package paren
  :ensure nil
  :custom
  (show-paren-delay 0.0)
  ;; Alternatives: 'child-frame (GUI popup) or t (echo area)
  (show-paren-context-when-offscreen 'overlay)
  :init
  (show-paren-mode 1))

(defun my/spacious-padding-on-frame (orig-fn frame)
  "Apply `spacious-padding' parameters to FRAME using a GUI frame's faces."
  (let ((face-frame (or (and (frame-live-p frame) (display-graphic-p frame) frame)
                        (seq-find #'display-graphic-p (frame-list))
                        (and (frame-live-p frame) frame))))
    (if face-frame
        (with-selected-frame face-frame
          (funcall orig-fn frame))
      (funcall orig-fn frame))))

(defun my/spacious-padding-inherit-margin (&rest _)
  "Keep `margin' inheriting `default' so daemon/client margins never turn black."
  (let (custom--inhibit-theme-enable)
    (custom-theme-set-faces
     'spacious-padding
     '(margin ((t :inherit default :background unspecified))))))

(use-package spacious-padding
  :custom
  (spacious-padding-widths
   '(:internal-border-width 0
     :header-line-width 0
     :mode-line-width 6
     :tab-width 0
     :right-divider-width 5
     :scroll-bar-width 0
     :fringe-width 8))
  :config
  (advice-add #'spacious-padding-set-parameters-of-frame
              :around #'my/spacious-padding-on-frame)
  (advice-add #'spacious-padding-set-faces
              :after #'my/spacious-padding-inherit-margin)
  (spacious-padding-mode 1))

(use-package ultra-scroll
  :init
  (setq scroll-conservatively 3
        scroll-margin 0)        ; important: scroll-margin>0 not yet supported
  :config
  (ultra-scroll-mode 1))

(use-package uniquify
  :ensure nil
  :custom
  (uniquify-buffer-name-style 'forward)
  (uniquify-separator "/")
  ;; don't muck with special buffers
  (uniquify-ignore-buffers-re "^\\*"))

;; Mission Control home buffer (`lisp/my-home.el')
(add-to-list 'load-path (expand-file-name "lisp" user-emacs-directory))

(defvar my/home--startup-done nil
  "Non-nil once `emacs-startup-hook' has finished processing CLI args.")

(defun my/home-maybe-open ()
  "Display `*home*' once startup and Elpaca finish, if no file was opened."
  (when (and my/home--startup-done
             (bound-and-true-p elpaca-after-init-time)
             (not noninteractive)
             (string= (buffer-name (window-buffer)) "*scratch*")
             (locate-library "magit-section")
             (require 'my-home nil t))
    (my-home)))

(defun my/home-on-startup ()
  "Record that Emacs startup finished and open `*home*' if Elpaca is ready."
  (setq my/home--startup-done t)
  (my/home-maybe-open))

(use-package my-home
  :ensure nil
  :commands (my-home my-home-open my-home-refresh)
  :init
  (add-hook 'emacs-startup-hook #'my/home-on-startup)
  (add-hook 'elpaca-after-init-hook #'my/home-maybe-open t))

;;;; Windowing

(use-package winner
  :ensure nil
  :defer t
  :init
  (add-hook 'emacs-startup-hook
            (lambda () (run-with-idle-timer 0.5 nil #'winner-mode 1))))

;;;; Themes & Fonts

(setq modus-themes-italic-constructs t)

(load-theme 'modus-vivendi-tinted t)

(use-package nerd-icons)

(use-package nerd-icons-completion
  :after (marginalia nerd-icons)
  :demand t
  :config
  (nerd-icons-completion-mode 1)
  (add-hook 'marginalia-mode-hook
            #'nerd-icons-completion-marginalia-setup)
  (nerd-icons-completion-marginalia-setup))

(use-package nerd-icons-corfu
  :after corfu
  :config
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

(set-face-attribute 'default nil :height 180)

;;;; Files & Directories

(defun my/enable-autorevert-once ()
  "Enable `global-auto-revert-mode' on the first visited file."
  (remove-hook 'find-file-hook #'my/enable-autorevert-once)
  (global-auto-revert-mode 1))

(use-package autorevert
  :ensure nil
  :defer t
  :init
  (add-hook 'find-file-hook #'my/enable-autorevert-once)
  :custom
  (auto-revert-avoid-polling t))

;; Batch Editing Directories & Files:
;; https://www.youtube.com/watch?v=1E0ThCSr8Qw
(use-package dired
  :ensure nil
  :defer t
  :custom
  (dired-listing-switches
   "-l --almost-all --human-readable --group-directories-first --no-group")
  ;; Keep prior Dired buffers alive mid-session so marks survive navigation for
  ;; `dirvish-yank'/`dirvish-move'; Dirvish cleans them up on quit/file open.
  (dired-kill-when-opening-new-dired-buffer nil)
  (dired-auto-revert-buffer t)
  (dired-dwim-target t)
  (dired-vc-rename-file t)
  (dired-create-destination-dirs 'ask)
  (dired-recursive-copies 'always)
  (dired-recursive-deletes 'top))

(defun my/dirvish--marked-count ()
  "Return total number of marked files across all live Dired buffers."
  (let ((regexp (dired-marker-regexp))
        (count 0))
    (dolist (buf (buffer-list))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (when (derived-mode-p 'dired-mode)
            (save-excursion
              (goto-char (point-min))
              (while (re-search-forward regexp nil t)
                (setq count (1+ count))))))))
    count))

(defun my/dirvish-unmark-all-buffers ()
  "Remove all marks across every live Dired buffer."
  (interactive)
  (let ((regexp (dired-marker-regexp))
        (cleared 0))
    (dolist (buf (buffer-list))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (when (derived-mode-p 'dired-mode)
            (save-excursion
              (goto-char (point-min))
              (when (re-search-forward regexp nil t)
                (dired-unmark-all-marks)
                (setq cleared (1+ cleared))))))))
    (force-mode-line-update t)
    (if (zerop cleared)
        (message "No marked files in any Dired buffer")
      (message "Cleared marks in %d Dired buffer%s"
               cleared (if (= cleared 1) "" "s")))))

(defun my/dirvish-unmark-all (&optional all-buffers)
  "Remove all marks in the current Dired buffer.
With prefix argument ALL-BUFFERS (`C-u'), clear marks in all live Dired buffers."
  (interactive "P")
  (if all-buffers
      (my/dirvish-unmark-all-buffers)
    (dired-unmark-all-marks)
    (force-mode-line-update t)))

;; No separate nerd-icons-dired declaration: Dirvish renders the icons.
(use-package dirvish
  :defer t
  :init
  (with-eval-after-load 'dired
    (dirvish-override-dired-mode 1))
  :custom
  (dirvish-default-layout nil)
  (dirvish-reuse-session nil)
  (dirvish-large-directory-threshold 20000)
  (dirvish-magick-program "convert")
  (dirvish-preview-dispatchers
   '(video image gif audio archive font pdf))
  (dirvish-attributes
   '(vc-state subtree-state nerd-icons collapse file-time file-size))
  (dirvish-header-line-format
   '(:left (path) :right (hints)))
  (dirvish-mode-line-format
   '(:left (sort symlink) :right (omit yank index)))
  :config
  (require 'transient)

  (dirvish-define-mode-line hints
    "Compact, responsive key hints in the Dirvish header line."
    (let* ((dv (dirvish-curr))
           (total-w (if (and dv (dv-curr-layout dv)) (frame-width) (window-width)))
           (path-w (string-width (or (ignore-errors (dirvish-path-ml)) "")))
           (avail (- total-w path-w 2))
           (wdired-p (derived-mode-p 'wdired-mode))
           (marked (unless wdired-p (my/dirvish--marked-count)))
           (tiers
            (cond
             (wdired-p
              (list (concat (propertize "WDired: " 'face 'font-lock-keyword-face)
                            (propertize "C-c C-c commit · C-c C-k abort " 'face 'shadow))
                    (propertize "C-c C-c save · C-c C-k abort " 'face 'shadow)))
             ((> marked 0)
              (let ((tag (propertize (format "%d marked: " marked) 'face 'dired-mark)))
                (list (concat tag (propertize "y paste · M-U clear · . file · + dir · e edit · ? menu " 'face 'shadow))
                      (concat tag (propertize "y paste · M-U clear · ? menu " 'face 'shadow))
                      (concat tag (propertize "y · M-U · ? " 'face 'shadow))
                      (propertize "? menu " 'face 'shadow))))
             (t
              (mapcar (lambda (s) (propertize s 'face 'shadow))
                      '(". file · + dir · e edit · C copy · R move · D del · m mark · y paste · ? menu "
                        ". + new · e edit · C/R/D · m mark · y paste · ? menu "
                        "e edit · C/R/D · y paste · ? menu "
                        "? menu ")))))
           (chosen (or (seq-find (lambda (s) (<= (string-width s) avail)) tiers) "")))
      chosen))

  (defun my/dirvish--menu-heading ()
    "Format the heading for `my/dirvish-menu', including staged mark count."
    (let* ((dir (abbreviate-file-name (dired-current-directory)))
           (count (my/dirvish--marked-count))
           (note (when (> count 0)
                   (format "%d %s marked across Dired buffers — ready for y (paste/move) or M-U (clear)"
                           count (if (= count 1) "file" "files")))))
      (dirvish--format-menu-heading (format "Dirvish — %s" dir) note)))

  (transient-define-prefix my/dirvish-menu ()
    "Unified Dired/Dirvish menu matching active buffer keybindings 1-to-1."
    [:description my/dirvish--menu-heading
     ["Files (CRUD)"
      ("."   "New file"              dired-create-empty-file)
      ("+"   "New folder"            dired-create-directory)
      ("e"   "Edit names (WDired)"   wdired-change-to-wdired-mode)
      ("C"   "Copy (DWIM)"           dired-do-copy)
      ("R"   "Rename / move (DWIM)"  dired-do-rename)
      ("D"   "Delete (Trash)"        dired-do-delete)
      ("w"   "Copy name / path..."   dirvish-file-info-menu)]
     ["Mark & Cross-Dir"
      ("m"   "Mark"                  dired-mark :transient t)
      ("u"   "Unmark"                dired-unmark :transient t)
      ("U"   "Unmark all (C-u: all)" my/dirvish-unmark-all)
      ("t"   "Toggle marks"          dired-toggle-marks :transient t)
      ("y"   "Paste / move here..."  dirvish-yank-menu)
      ("*"   "More mark cmds..."     dirvish-mark-menu)
      ("M-U" "Clear all staged"      my/dirvish-unmark-all-buffers)]
     ["Navigate & Filter"
      ("h"   "Parent dir"            dired-up-directory)
      ("l"   "Open / enter"          dired-find-file)
      ("o"   "Open other window"     dired-find-file-other-window)
      ("TAB" "Toggle folder tree"    dirvish-subtree-toggle)
      ("/"   "Filter live"           dirvish-narrow)
      ("F"   "Find files (fd)"       dirvish-fd)
      ("g"   "Refresh"               revert-buffer)
      ("q"   "Quit"                  dirvish-quit)]
     ["View & Tools"
      ("V"   "Toggle preview"        dirvish-layout-toggle)
      ("s"   "Sort..."               dirvish-quicksort)
      ("a"   "Display columns..."    dirvish-setup-menu)
      ("("   "Hide details"          dired-hide-details-mode)
      ("M-o" "Toggle hidden"         dired-omit-mode)
      ("!"   "Shell command"         dired-do-shell-command)
      ("&"   "Async shell cmd"       dired-do-async-shell-command)]])
  :bind
  (:map dirvish-mode-map
   ;; Navigation (pairs with Meow motion's j/k)
   ("h"         . dired-up-directory)
   ("l"         . dired-find-file)
   ("TAB"       . dirvish-subtree-toggle)
   ("<backtab>" . dirvish-subtree-remove)
   ;; File creation, inline edit, search & view
   ("."         . dired-create-empty-file)
   ("e"         . wdired-change-to-wdired-mode)
   ("U"         . my/dirvish-unmark-all)
   ("M-U"       . my/dirvish-unmark-all-buffers)
   ("/"         . dirvish-narrow)
   ("F"         . dirvish-fd)
   ("V"         . dirvish-layout-toggle)
   ("M-l"       . dirvish-layout-switch)
   ("M-o"       . dired-omit-mode)
   ;; Discoverable Transient menus
   ("?"         . my/dirvish-menu)
   ("a"         . dirvish-setup-menu)
   ("s"         . dirvish-quicksort)
   ("*"         . dirvish-mark-menu)
   ("y"         . dirvish-yank-menu)
   ("w"         . dirvish-file-info-menu)))

;;;; Emacs Core Packages

(use-package project
  :ensure nil
  :defer t
  :custom
  (project-vc-extra-root-markers '(".project"))
  :config
  (keymap-set project-prefix-map "d" #'project-dired)
  (setq project-switch-commands
        (mapcar (lambda (entry)
                  (if (eq (car entry) 'project-find-dir)
                      '(project-dired "Dirvish" ?d)
                    entry))
                project-switch-commands)))

(use-package isearch
  :ensure nil
  :defer t
  :custom
  (isearch-lazy-count t)
  (lazy-count-prefix-format "(%s/%s) "))

(use-package ediff
  :ensure nil
  :defer t
  :custom
  (ediff-window-setup-function 'ediff-setup-windows-plain))  ; Ediff uses the existing frame

(use-package difftastic
  :commands (difftastic-buffers
             difftastic-files
             difftastic-magit-diff
             difftastic-magit-show
             difftastic-magit-diff-buffer-file))

(use-package minibuffer
  :ensure nil
  :hook (minibuffer-setup . cursor-intangible-mode)
  :custom
  (enable-recursive-minibuffers t)
  ;; These govern completion, not all forms of searching.
  (completion-ignore-case t)
  (read-buffer-completion-ignore-case t)
  (read-extended-command-predicate #'command-completion-default-include-p)
  (minibuffer-prompt-properties
   '(read-only t cursor-intangible t face minibuffer-prompt)))

(use-package emacs
  :ensure nil
  :hook
  ((prog-mode . display-line-numbers-mode)
   (text-mode . visual-line-mode))
  :init
  (setq use-short-answers t
        inhibit-startup-message t)
  (blink-cursor-mode -1)
  (tooltip-mode -1)
  (global-hl-line-mode 1)
  (column-number-mode 1)
  (delete-selection-mode 1)
  (context-menu-mode 1)
  (windmove-default-keybindings 'super)
  :custom
  ;; UI & display
  (line-spacing 1)
  (x-underline-at-descent-line nil)
  (indicate-buffer-boundaries 'left)
  (display-line-numbers-width 3)
  (switch-to-buffer-obey-display-actions t)
  (kill-buffer-quit-windows t)
  ;; Editing & files
  (text-mode-ispell-word-completion nil)
  (sentence-end-double-space nil)
  (apropos-do-all t)
  (backup-by-copying t)
  (version-control t)
  (kept-new-versions 6)
  (delete-old-versions t)
  (delete-by-moving-to-trash t))

(defun my/post-init-finalize ()
  "Enable post-startup settings and load `custom-file'."
  (setq load-prefer-newer t)
  (when (and custom-file (file-exists-p custom-file))
    (load custom-file 'noerror 'nomessage)))

(add-hook 'elpaca-after-init-hook #'my/post-init-finalize 90)
