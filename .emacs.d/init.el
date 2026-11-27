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
  (setq custom-file (no-littering-expand-etc-file-name "custom.el"))
  (load custom-file 'noerror 'nomessage))

(defvar my/fish-shell "/opt/local/bin/fish"
  "Fish executable used for macOS environment import and Ghostel.")

;; macOS input
(when (eq system-type 'darwin)
  (setq ns-right-option-modifier 'super
        ns-right-control-modifier 'alt))

(use-package exec-path-from-shell
  :if (eq system-type 'darwin)
  :ensure (:wait t)
  :demand t
  :custom
  (exec-path-from-shell-shell-name my/fish-shell)
  (exec-path-from-shell-arguments '("-l"))
  (exec-path-from-shell-variables
   '("PATH" "MANPATH" "LANG" "LC_ALL"
     "SSH_AUTH_SOCK" "JAVA_HOME" "JJ_CONFIG"
     ;; Uncomment as needed for `gptel' / `agent-shell':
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
  (add-to-list 'vertico-multiform-categories '(embark-keybinding grid)))

;; Persist history over Emacs restarts. Vertico sorts by history position.
(use-package savehist
  :ensure nil
  :custom
  (savehist-additional-variables '(corfu-history))
  :init
  (savehist-mode 1))

(use-package corfu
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
  (global-corfu-mode 1)
  (corfu-history-mode 1)
  (corfu-popupinfo-mode 1))

(use-package corfu-popupinfo
  :ensure nil
  :after corfu
  :bind
  (:map corfu-popupinfo-map
   ("M-d" . corfu-popupinfo-toggle)
   ("M-p" . corfu-popupinfo-scroll-down)
   ("M-n" . corfu-popupinfo-scroll-up)))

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
     (eglot (styles orderless))
     (eglot-capf (styles orderless)))))

;; https://kristofferbalintona.me/posts/202203130102/
;; https://www.youtube.com/watch?v=Vx0bSKF4y78&t=768s
(use-package cape
  :demand t
  :bind ("C-c c" . cape-prefix-map)
  :init
  (add-hook 'completion-at-point-functions #'cape-file -10)
  (add-hook 'completion-at-point-functions #'cape-keyword 90)
  (add-hook 'completion-at-point-functions #'cape-dabbrev 91)
  :config
  (defun my/dev-capf-setup ()
    "Combine active CIDER/Eglot Capfs without clobbering global Capfs."
    (let ((primary
           (delq nil
                 (list (when (bound-and-true-p cider-mode)
                         #'cider-complete-at-point)
                       (when (and (fboundp 'eglot-managed-p) (eglot-managed-p))
                         #'eglot-completion-at-point)))))
      (if primary
          (setq-local completion-at-point-functions
                      (list #'cape-file
                            (apply #'cape-capf-super
                                   (append primary '(cape-keyword cape-dabbrev)))
                            t))
        (kill-local-variable 'completion-at-point-functions))))
  (add-hook 'eglot-managed-mode-hook #'my/dev-capf-setup)
  (add-hook 'cider-mode-hook #'my/dev-capf-setup))

(use-package text-mode
  :ensure nil
  :hook
  (text-mode . visual-line-mode)
  :custom
  (text-mode-ispell-word-completion nil))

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

(defun my/meow-normal-in-edit-mode ()
  (when (bound-and-true-p meow-motion-mode)
    (meow-normal-mode 1)))

(use-package grep
  :ensure nil
  :defer t
  :hook (grep-edit-mode . my/meow-normal-in-edit-mode)
  :bind (:map grep-mode-map
              ("e" . grep-change-to-grep-edit-mode)))

(use-package xref
  :ensure nil
  :defer t
  :hook (xref-edit-mode . my/meow-normal-in-edit-mode))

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

;; Setup: https://github.com/karthink/gptel
(use-package gptel :defer t)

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

(use-package eglot
  :ensure nil
  :defer t)

;; Terminal

(defun my/ghostel-setup ()
  "Disable Meow and `global-hl-line-mode' locally inside Ghostel buffers."
  (when (bound-and-true-p meow-mode)
    (meow-mode -1))
  (setq-local global-hl-line-mode nil))

(use-package ghostel
  :commands (ghostel ghostel-status-next)
  :hook
  ((elpaca-after-init . ghostel-status-indicator-mode)
   (ghostel-mode . my/ghostel-setup))
  :custom
  (ghostel-shell (list my/fish-shell "--login" "--interactive"))
  (ghostel-initial-input-mode 'semi-char)
  (ghostel-shell-integration t)
  (ghostel-detect-password-prompts nil)
  (ghostel-enable-osc52 t)
  (ghostel-status-auto-acknowledge 'seen)
  :bind
  (:map ghostel-semi-char-mode-map
   ("s-v" . ghostel-yank)
   :map ghostel-char-mode-map
   ("s-v" . ghostel-yank)))

(use-package ghostel-project
  :ensure nil
  :defer t
  :init
  (with-eval-after-load 'project
    (keymap-set project-prefix-map "M" #'ghostel-project-list-buffers)
    (add-to-list 'project-switch-commands
                 '(ghostel-project-list-buffers "Ghostel buffers") t)))

(use-package consult-ghostel
  :ensure nil
  :hook (elpaca-after-init . consult-ghostel-mode)
  :bind (("C-x m" . consult-ghostel))
  :init
  (with-eval-after-load 'project
    (keymap-set project-prefix-map "m" #'consult-ghostel-project)
    (add-to-list 'project-switch-commands
                 '(consult-ghostel-project "Ghostel") t)))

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

(use-package transient :defer t)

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
                 '(majutsu "Majutsu") t))
  :config
  (with-eval-after-load 'embark
    (require 'majutsu-embark nil t)))

(use-package vc
  :ensure nil
  :custom
  (vc-allow-async-diff t)
  (vc-async-checkin t)
  :config
  ;; Prefer Jujutsu over Git in colocated repositories.
  (setq vc-handled-backends
        (cons 'JJ (delq 'JJ vc-handled-backends))))

(use-package vc-jj
  :demand t)

(use-package diff-mode
  :ensure nil
  :defer t
  :custom
  (diff-font-lock-syntax 'hunk-also)
  (diff-refine 'navigation))

(defun my/diff-hl-refresh-visible-buffers ()
  "Refresh `diff-hl' in visible file-visiting buffers after Majutsu updates."
  (dolist (win (window-list nil 'no-minibuf))
    (with-current-buffer (window-buffer win)
      (when (and (bound-and-true-p diff-hl-mode)
                 buffer-file-name)
        (diff-hl-update)))))

(use-package diff-hl
  :hook
  ((elpaca-after-init . global-diff-hl-mode)
   (magit-pre-refresh . diff-hl-magit-pre-refresh)
   (magit-post-refresh . diff-hl-magit-post-refresh)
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
  (flymake-no-changes-timeout 0.5)
  (flymake-show-diagnostics-at-end-of-line 'short))

;; Janet
(use-package janet-mode
  :mode "\\.janet\\'")

;; GLSL
(use-package glsl-mode
  :mode ("\\.glsl\\'" "\\.vert\\'" "\\.frag\\'"))

;; Markdown
(use-package markdown-mode
  :mode ("\\.md\\'" . gfm-mode)
  :hook (markdown-mode . visual-fill-column-mode)
  :custom
  (markdown-header-scaling t)
  (markdown-fontify-code-blocks-natively t)
  (markdown-max-image-size '(600 . 400))
  (markdown-hide-markup nil)
  (markdown-command "pandoc"))

(use-package visual-fill-column
  :defer t
  :custom
  (visual-fill-column-width 90)
  (visual-fill-column-center-text t))

;; Avy
(defun my/avy-goto-delimiter ()
  (interactive)
  (avy-jump "[][(){}\"]"))

(defvar avy-all-windows)
(defvar avy-action)

(defun my/avy-symex (&optional force)
  "Select an opening delimiter in this window and enter Symex.
With prefix argument FORCE, bypass the Symex entry guard."
  (interactive "P")
  (unless (or force (my/symex-supported-p))
    (user-error "Symex is not configured for %s (use C-u to force)" major-mode))
  (let ((avy-all-windows nil)
        (avy-action nil)
        (current-prefix-arg nil))
    (avy-jump (rx (or "(" "[" "{" "\""))
              :pred (lambda ()
                      (save-match-data
                        (save-excursion
                          (let ((ppss (syntax-ppss (match-beginning 0))))
                            ;; Exclude strings (including closing quotes),
                            ;; comments, and escaped delimiters like `?\('.
                            (not (or (nth 8 ppss) (nth 5 ppss)))))))
              :action (lambda (position)
                        (avy-action-goto position)
                        (my/symex-enter force)))))

(use-package avy
  :demand t
  :config
  (avy-setup-default)
  :bind
  (("s-a" . avy-goto-char-timer)
   ("s-s" . my/avy-goto-delimiter))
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
  :custom
  (treesit-auto-install-grammar 'ask)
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

(defun my/symex-supported-p ()
  "Entry policy: allow Symex in configured Lisp modes or buffers with a parser.
Note that an embedded Tree-sitter parser may cover only part of a buffer."
  (or (derived-mode-p (bound-and-true-p symex-lisp-modes))
      (and (fboundp 'treesit-parser-list)
           (treesit-parser-list))))

(defun my/symex-enter (&optional force)
  "Enter Symex mode according to `my/symex-supported-p'.
With prefix argument FORCE, bypass the guard without adding a parser."
  (interactive "P")
  (if (or force (my/symex-supported-p))
      (symex-mode-interface)
    (user-error "Symex is not configured for %s (use C-u to force)" major-mode)))

(use-package symex-core
  :ensure (:host github :repo "drym-org/symex.el"
           :files ("symex-core/symex*.el"))
  :config
  (add-to-list 'symex-lisp-modes 'janet-mode))

(use-package symex
  :after symex-core
  :demand t
  :ensure (:host github :repo "drym-org/symex.el"
           :files ("symex/symex*.el" "symex/doc/*.texi" "symex/doc/figures"))
  :bind
  ;; Uses Right-Control + `;' (preserves `s-;' for `embark-act').
  ("A-;" . my/symex-enter)
  :config
  (symex-mode 1))

(use-package symex-ide
  :after symex
  :demand t
  :ensure (:host github :repo "drym-org/symex.el"
           :files ("symex-ide/symex*.el"))
  :config
  (symex-ide-mode 1))

;;;; Meow <-> Symex State Bridge

;; Verify exact command names against your installed Symex revision via:
;;   M-x describe-keymap RET symex-editing-mode-map
;; Especially check the bindings for `a', `A', `w', `W', `C', and `RET'.
(defvar my/symex-insert-exit-commands
  '(symex-insert-before
    symex-insert-after
    symex-insert-at-beginning
    symex-append-at-end
    symex-change
    symex-open-line-after
    symex-open-line-before
    symex-enter-lowest)
  "Symex commands that should land in Meow Insert when they succeed.")

(defvar-local my/symex--entered-from-motion nil
  "Non-nil if Symex was entered from Meow `motion' state.")

(defvar-local my/symex--exit-to-insert nil
  "Non-nil when a successful Symex insertion command is exiting to Insert.")

;; Keep private Meow state helpers isolated in one place so
;; `meow-switch-state-hook' continues to run on every transition.
(defun my/symex--meow-state ()
  "Return the current Meow state symbol."
  (meow--current-state))

(defun my/symex--meow-switch (state)
  "Switch Meow to STATE, running `meow-switch-state-hook'."
  (when (bound-and-true-p meow-mode)
    (meow--switch-state state)))

(defun my/symex--reset-exit-flag ()
  "Clear any leftover insert-exit flag before the next Symex command."
  (setq my/symex--exit-to-insert nil))

(defun my/symex--insert-exit-around (orig-fn &rest args)
  "Request Meow Insert only after ORIG-FN completes without error or quit."
  (let ((was-active (bound-and-true-p symex-editing-mode)))
    (prog1 (apply orig-fn args)
      ;; Reached only when ORIG-FN returned normally.
      (when was-active
        (if (bound-and-true-p symex-editing-mode)
            ;; Standard Lithium :exit command; mode exits next in unwind-protect.
            (setq my/symex--exit-to-insert t)
          ;; Command exited Symex internally before returning.
          (my/symex--meow-switch 'insert))))))

(defun my/symex-on-enter ()
  "Enter Meow's `symex' state after `symex-editing-mode' activates."
  (when (bound-and-true-p meow-mode)
    (setq my/symex--entered-from-motion (eq (my/symex--meow-state) 'motion)
          my/symex--exit-to-insert nil)
    (add-hook 'pre-command-hook #'my/symex--reset-exit-flag nil t)
    (my/symex--meow-switch 'symex)))

(defun my/symex-on-exit ()
  "Leave Meow's `symex' state after `symex-editing-mode' deactivates.
Successful insertion commands enter Insert; ordinary exits restore
Motion if entry came from Motion, otherwise Normal."
  (remove-hook 'pre-command-hook #'my/symex--reset-exit-flag t)
  (let ((to-insert my/symex--exit-to-insert)
        (return-motion my/symex--entered-from-motion))
    (setq my/symex--exit-to-insert nil
          my/symex--entered-from-motion nil)
    (my/symex--meow-switch
     (cond (to-insert 'insert)
           (return-motion 'motion)
           (t 'normal)))))

(defface meow-symex-cursor
  '((t :inherit meow-beacon-cursor))
  "Cursor face used in Meow's `symex' state."
  :group 'meow)

(defvar meow-symex-state-keymap
  (let ((map (make-sparse-keymap)))
    (suppress-keymap map t)
    map)
  "Fallback keymap for Meow's `symex' state.")

(with-eval-after-load 'meow
  (meow-define-state symex
    "Meow state active while `symex-editing-mode' is enabled."
    :lighter " [S]"
    :keymap meow-symex-state-keymap
    :face meow-symex-cursor)
  (setq meow-cursor-type-symex 'hollow)
  (add-to-list 'meow-replace-state-name-list '(symex . "SYMEX")))

(with-eval-after-load 'symex
  (dolist (cmd my/symex-insert-exit-commands)
    (advice-add cmd :around #'my/symex--insert-exit-around))
  (add-hook 'symex-editing-mode-post-entry-hook #'my/symex-on-enter)
  (add-hook 'symex-editing-mode-post-exit-hook #'my/symex-on-exit))

;; Wrapping Function

(defvar meow-char-thing-table)
(declare-function meow-thing-prompt "meow-thing")

(setq delete-pair-blink-delay 0)

(defun my/wrap--scan-bounds (start n)
  "Return (BEG . END) for N balanced sexps from START, or nil.
Skips whitespace and comments, and includes adjacent prefix characters."
  (let ((parse-sexp-ignore-comments t))
    (when-let* ((end (condition-case nil
                         (scan-sexps start n)
                       (scan-error nil)))
                (beg (condition-case nil
                         (scan-sexps end (- n))
                       (scan-error nil))))
      (when (if (> n 0) (<= start beg) (<= beg start))
        (let ((lo (min beg end))
              (hi (max beg end)))
          (save-excursion
            (goto-char lo)
            (backward-prefix-chars)
            (cons (if (> n 0) (max start (point)) (point)) hi)))))))

(defun my/wrap-region-or-sexp (open close &optional arg)
  "Wrap active region, or ARG sexps at point, with literal OPEN and CLOSE.
With no active region and no prefix ARG, wraps the sexp at point (even
from inside a symbol).  On horizontal whitespace, wraps the next sexp
instead of the preceding one.  With numeric ARG, wraps N sexps starting
at the current symbol boundary when inside a symbol; ARG 0 (or no sexp
found without ARG) inserts an empty pair with point inside."
  (let* ((region-p (use-region-p))
         (bounds
          (cond
           (region-p
            (cons (region-beginning) (region-end)))
           (arg
            (let ((n (prefix-numeric-value arg)))
              (unless (zerop n)
                (let* ((inside (bounds-of-thing-at-point 'symbol))
                       (start (if (and inside (< (car inside) (point) (cdr inside)))
                                  (if (> n 0) (car inside) (cdr inside))
                                (point))))
                  (or (my/wrap--scan-bounds start n)
                      (user-error "No balanced sexp to wrap"))))))
           (t
            (or (unless (looking-at-p "[ \t]")
                  (bounds-of-thing-at-point 'sexp))
                (my/wrap--scan-bounds (point) 1))))))
    (if (not bounds)
        (progn
          (insert open close)
          (backward-char (length close)))
      (let ((beg (car bounds))
            (end (cdr bounds)))
        (atomic-change-group
          (goto-char end)
          (insert close)
          (goto-char beg)
          (insert open)
          (when region-p
            (deactivate-mark))
          ;; Leave point on the opening delimiter (ideal for Meow,
          ;; `delete-pair', and Symex).
          (goto-char beg))))))

(defvar my/wrap-alist
  '((?r round  "("  ")")
    (?s square "["  "]")
    (?c curly  "{"  "}")
    (?g string "\"" "\"")
    (?l code   "`"  "`")
    (?u unwrap nil  nil))
  "Alist of (CHAR LABEL OPEN CLOSE) for `my/wrap'.")

(defun my/wrap (&optional arg)
  "Prompt for a delimiter and wrap the region or ARG sexps.
Choose `u' to run `delete-pair' with ARG (unwraps the pair following
point, or preceding point with a negative ARG, when recognized by the
mode's `forward-sexp' and `insert-pair-alist')."
  (interactive "P")
  (require 'meow)
  (let ((ch (let ((meow-char-thing-table
                   (mapcar (lambda (entry)
                             (cons (car entry) (cadr entry)))
                           my/wrap-alist)))
              (meow-thing-prompt "Wrap: "))))
    (when ch
      (pcase (assq ch my/wrap-alist)
        (`(,_ unwrap . ,_)     (delete-pair arg))
        (`(,_ ,_ ,open ,close) (my/wrap-region-or-sexp open close arg))
        (_ (user-error "Unknown wrap key: %s"
                       (key-description (vector ch))))))))

(keymap-global-set "C-c w" #'my/wrap)

;; Meow Spacebar Prefixes
(defvar my/leader-prefixes (make-hash-table :test #'equal)
  "Private Meow leader prefix symbols keyed by display title.")

(defun my/leader-prefix (title)
  "Return the private leader prefix symbol named TITLE."
  (or (gethash title my/leader-prefixes)
      (error "No leader prefix named %S" title)))

(defun my/leader-prefix-define (title bindings)
  "Define or replace TITLE with BINDINGS, preserving its symbol identity.
Each binding is (KEY COMMAND) or (KEY :prefix TITLE)."
  (unless (stringp title)
    (error "Leader prefix title must be a string: %S" title))
  (let ((symbol (or (gethash title my/leader-prefixes)
                    (make-symbol title)))
        (map (make-sparse-keymap)))
    (dolist (binding bindings)
      (pcase binding
        (`(,key :prefix ,prefix-title)
         (unless (stringp prefix-title)
           (error "Prefix reference must be a string: %S" prefix-title))
         (keymap-set map key (my/leader-prefix prefix-title)))
        (`(,key ,command)
         (keymap-set map key command))
        (_ (error "Invalid leader binding: %S" binding))))
    (fset symbol map)
    (puthash title symbol my/leader-prefixes)
    symbol))

(defmacro my/defleader-prefix (title &rest bindings)
  "Define a private Meow leader prefix named TITLE."
  (declare (indent 1))
  `(my/leader-prefix-define ,title ',bindings))

;; Cider Helper Function
(defun my/cider-clear-repl ()
  "Clear the associated REPL, including when invoked from Clojure source."
  (interactive)
  (require 'cider)
  (cider-find-and-clear-repl-output t))

;; https://github.com/meow-edit/meow/blob/master/COMMANDS.org
(use-package meow
  :config
  (defun meow-setup ()
    ;; Keymap Definitions
    (my/defleader-prefix "active buffer"
      ("s" replace-string)
      ("w" delete-trailing-whitespace)
      ("i" indent-region))

    (my/defleader-prefix "eglot"
      ("s" eglot)
      ("q" eglot-shutdown)
      ("a" eglot-code-actions)
      ("r" eglot-rename)
      ("f" eglot-format-buffer)
      ("d" consult-flymake)
      ("D" flymake-show-project-diagnostics))
    
    (my/defleader-prefix "cider"
      ;; connection/session
      ("j" cider-jack-in)
      ("J" cider-jack-in-cljs)
      ("c" cider-connect-clj)
      ("C" cider-connect-cljs)
      ("q" cider-quit)
      ("r" cider-restart)
      ("s" sesman-browser)

      ;; eval/load
      ("e" cider-eval-defun-at-point)
      ("E" cider-eval-last-sexp)
      ("b" cider-eval-buffer)
      ("l" cider-load-buffer)
      ("R" cider-eval-region)
      ("p" cider-pprint-eval-defun-at-point)
      ("i" cider-inspect-last-result)

      ;; repl
      ("z" cider-switch-to-repl-buffer)
      ("Z" cider-switch-to-last-clojure-buffer)
      ("x" my/cider-clear-repl)
      ("n" cider-repl-set-ns)

      ;; navigation/docs
      ("." cider-find-var)
      ("," cider-pop-back)
      ("d" cider-doc)
      ("D" cider-clojuredocs)
      ("a" cider-apropos)

      ;; tests/debug
      ("t" cider-test-run-test)
      ("T" cider-test-run-ns-tests)
      ("P" cider-test-run-project-tests)
      ("F" cider-test-rerun-failed-tests)
      ("g" cider-debug-defun-at-point)

      ;; refresh/refactor
      ;; cljr-refactor currently isn't declared & installed
      ;; ("m" cljr-rename-symbol)
      ;; ("A" cljr-add-require-to-ns)
      ;; ("N" cljr-clean-ns)
      ("u" cider-ns-refresh)
      ("f" cider-format-buffer)
      )

    (my/defleader-prefix "hunks"
      ("n" diff-hl-next-hunk)
      ("p" diff-hl-previous-hunk)
      ("h" diff-hl-show-hunk)
      ("r" diff-hl-revert-hunk)
      ("u" diff-hl-update))

    (my/defleader-prefix "dev"
      ("i" consult-imenu)
      ("o" consult-outline)
      ("j" majutsu)
      ("J" majutsu-log)
      ("d" vc-diff)           ; current file diff via vc-jj (async)
      ("D" vc-root-diff)      ; full workspace diff via vc-jj (async)
      ("E" majutsu-ediff)     ; 2/3-way visual diff & conflict resolution
      ("a" vc-annotate)       ; blame via vc-jj
      ("B" difftastic-buffers)
      ("h" :prefix "hunks")
      ("e" :prefix "eglot")
      ("c" :prefix "cider"))

    (my/defleader-prefix "files"
      ("f" find-file)
      ("d" consult-dir)
      ("r" consult-recent-file)
      ("c" cape-file)
      ("R" rename-visited-file)
      ("D" dired-jump)    
      ("X" delete-file)    
      ("s" save-buffer))

    (my/defleader-prefix "buffers"
      ("b"  consult-buffer)
      ("X"  kill-buffer)
      ("R"  revert-buffer)
      ("s"  scratch-buffer)
      ("i"  ibuffer))

    (my/defleader-prefix "windows"
      ("h" windmove-left)
      ("j" windmove-down)
      ("k" windmove-up)
      ("l" windmove-right)
      ("v" split-window-right)
      ("s" split-window-below)
      ("a" ace-window)
      ("X" delete-window)
      ("O" delete-other-windows)
      ("=" balance-windows)
      ("t" window-layout-transpose)
      ("u" winner-undo)
      ("r" winner-redo)
      ("w" consult-buffer-other-window)
      ("f" consult-buffer-other-frame))

    (my/defleader-prefix "tools"
      ("t" consult-ghostel)
      ("p" ghostel-project-new)
      ("a" consult-ghostel-project)
      ("s" consult-ghostel-status)
      ("n" ghostel-status-next))

    (my/defleader-prefix "project"
      ("p" project-switch-project)
      ("f" project-find-file)
      ("d" project-dired)
      ("j" majutsu)
      ("t" ghostel-project-new)
      ("b" consult-project-buffer))
    
    (my/defleader-prefix "search"
      ("s" consult-ripgrep)
      ("l" consult-line)
      ("L" consult-line-multi)
      ("d" xref-find-definitions)
      ("r" xref-find-references)   
      ("b" xref-go-back))

    (my/defleader-prefix "narrow"
      ("r" narrow-to-region)    
      ("f" narrow-to-defun)    
      ("w" widen))
    
    (my/defleader-prefix "help"
      ("h" helpful-at-point)
      ("k" embark-bindings))
   
    (meow-leader-define-key   
     (cons "a" (my/leader-prefix "active buffer"))
     (cons "d" (my/leader-prefix "dev"))
     (cons "f" (my/leader-prefix "files"))
     (cons "b" (my/leader-prefix "buffers"))
     (cons "w" (my/leader-prefix "windows"))
     (cons "t" (my/leader-prefix "tools"))
     (cons "p" (my/leader-prefix "project"))
     (cons "s" (my/leader-prefix "search"))
     (cons "n" (my/leader-prefix "narrow"))
     (cons "?" (my/leader-prefix "help"))
     '("j" . "H-j")
     '("k" . "H-k")
     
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
    (meow-motion-overwrite-define-key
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
     '("T" . my/avy-symex)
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
     '("s" . my/wrap)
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

(use-package frame
  :ensure nil
  :init
  (tool-bar-mode -1)
  (menu-bar-mode -1)
  (blink-cursor-mode -1)
  (global-hl-line-mode 1)
  (column-number-mode 1)
  (line-number-mode 1)
  (delete-selection-mode 1)
  :custom
  (line-spacing 1)
  (x-underline-at-descent-line nil)
  (indicate-buffer-boundaries 'left)
  (display-line-numbers-width 3))

(use-package paren
  :ensure nil
  :custom
  (show-paren-delay 0.0)
  ;; Alternatives: 'child-frame (GUI popup) or t (echo area)
  (show-paren-context-when-offscreen 'overlay)
  :init
  (show-paren-mode 1))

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
  (spacious-padding-subtle-frame-lines nil)
  :config
  (spacious-padding-mode 1))

(use-package ultra-scroll
  ;:vc (:url "https://github.com/jdtsmith/ultra-scroll") ; if desired (emacs>=v30)
  :init
  (setq scroll-conservatively 3 ; or whatever value you prefer, since v0.4
        scroll-margin 0)        ; important: scroll-margin>0 not yet supported
  :config
  (ultra-scroll-mode 1))

(use-package uniquify
  :ensure nil
  :config
  (setq uniquify-buffer-name-style 'forward)
  (setq uniquify-separator "/")
  ;; rename after killing uniquified
  (setq uniquify-after-kill-buffer-p t)    
  ;; don't muck with special buffers
  (setq uniquify-ignore-buffers-re "^\\*"))

;; Customize later: https://github.com/emacs-dashboard/emacs-dashboard
(use-package dashboard
  :after nerd-icons
  :demand t
  :custom
  (dashboard-projects-backend 'project-el)
  (dashboard-items '((projects  . 6)
                     (registers . 6)
                     (recents   . 15)
                     (bookmarks . 15)))
  (dashboard-display-icons-p t)
  (dashboard-icon-type 'nerd-icons)
  (dashboard-set-heading-icons t)
  (dashboard-set-file-icons t)
  :init
  (setq initial-buffer-choice #'dashboard-open)
  ;; Append (`t') so list population runs before dashboard initialization.
  (add-hook 'elpaca-after-init-hook #'dashboard-insert-startupify-lists t)
  (add-hook 'elpaca-after-init-hook #'dashboard-initialize t))

;;;; Windowing

(use-package winner
  :ensure nil
  :init
  (winner-mode 1))

;;;; Themes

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

;;;; Fonts

(setq inhibit-compacting-font-caches t)

(set-face-attribute 'default nil :height 180)

;;;; File Management

(use-package files
  :ensure nil
  :custom
  (backup-by-copying t)
  (version-control t)
  (kept-new-versions 6)
  (kept-old-versions 2)
  (delete-old-versions t)
  (vc-make-backup-files nil)
  (delete-by-moving-to-trash t))

(use-package consult-dir
  :after vertico
  :bind (("C-x C-d" . consult-dir)
	 :map vertico-map
         ("C-x C-d" . consult-dir)
         ("C-x C-j" . consult-dir-jump-file)))

(use-package autorevert
  :ensure nil
  :init
  (global-auto-revert-mode 1)
  :custom
  (auto-revert-avoid-polling t)
  (auto-revert-check-vc-info nil))

(use-package ace-window
  :bind
  ("s-/" . ace-window)
  :custom
  (aw-keys '(?a ?s ?d ?f ?g ?h ?j ?k ?l)))

;; TODO: Consider using Frames Only Mode later
;; https://github.com/davidshepherd7/frames-only-mode
;; (use-package frames-only-mode)

;;;; Files

;; Batch Editing Directories & Files:
;; https://www.youtube.com/watch?v=1E0ThCSr8Qw
(use-package dired
  :ensure nil
  :custom
  (dired-kill-when-opening-new-dired-buffer t)
  (dired-vc-rename-file t))

;; No separate nerd-icons-dired declaration: Dirvish renders the icons.
(use-package dirvish
  :after (dired nerd-icons)
  :demand t
  :custom
  (dirvish-attributes
   '(vc-state subtree-state nerd-icons collapse file-time file-size))
  :config
  (dirvish-override-dired-mode 1))

;;;; Emacs Core Packages

(use-package project
  :ensure nil
  :custom
  (project-vc-extra-root-markers '(".project")))

(use-package isearch
  :ensure nil
  :custom
  (isearch-lazy-count t)
  (lazy-count-prefix-format "(%s/%s) ")
  (lazy-count-suffix-format nil))

(use-package ediff
  :ensure nil
  :custom
  (ediff-window-setup-function 'ediff-setup-windows-plain))  ; Ediff uses the existing frame

(use-package difftastic
  :commands (difftastic-buffers
             difftastic-files
             difftastic-magit-diff
             difftastic-magit-show
             difftastic-magit-diff-buffer-file))

(use-package difftastic-bindings
  :ensure nil
  :hook (elpaca-after-init . difftastic-bindings-mode))

(use-package prog-mode
  :ensure nil
  :hook
  (prog-mode . display-line-numbers-mode))

(use-package minibuffer
  :ensure nil
  :hook (minibuffer-setup . cursor-intangible-mode)
  :custom
  (enable-recursive-minibuffers t)
  ;; These govern completion, not all forms of searching.
  (completion-ignore-case t)
  (read-file-name-completion-ignore-case t)
  (read-buffer-completion-ignore-case t)
  (read-extended-command-predicate #'command-completion-default-include-p)
  (minibuffer-prompt-properties
   '(read-only t cursor-intangible t face minibuffer-prompt)))

(use-package emacs
  :ensure nil
  :init
  (setq use-short-answers t)
  (setq inhibit-startup-message t)
  :config
  (windmove-default-keybindings 'super)
  (context-menu-mode 1)
  (tooltip-mode -1)
  :custom
  ;; Fix archaic defaults
  (sentence-end-double-space nil)
  (apropos-do-all t) ;; Apropos commands perform more extensive searches than default.
  (load-prefer-newer t) ;; Prevents stale elisp bytecode
  ;; UI tweaks
  (switch-to-buffer-obey-display-actions t) ; Make switching buffers more consistent
  (kill-buffer-quit-windows t)
  (show-trailing-whitespace nil))
