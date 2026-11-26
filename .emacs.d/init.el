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

(setq use-package-always-ensure t)

(use-package compat)

;;;; Immediate no-littering
(use-package no-littering
  :ensure (:wait t)
  :demand t
  :config
  (let ((lock-dir (no-littering-expand-var-file-name "locks/")))
    (make-directory lock-dir t)
    (setq lock-file-name-transforms `((".*" ,lock-dir t))))
  (let ((auto-save-dir (no-littering-expand-var-file-name "auto-save/"))
        (backup-dir (no-littering-expand-var-file-name "backup/")))
    (make-directory auto-save-dir t)
    (make-directory backup-dir t)
    (setq auto-save-file-name-transforms `((".*" ,auto-save-dir t))
          backup-directory-alist `(("." . ,backup-dir))))
  (setq custom-file (no-littering-expand-etc-file-name "custom.el")))

(defun my/load-custom-file ()
  "Load saved customizations after Elpaca has configured packages."
  (load custom-file 'noerror 'nomessage))

(add-hook 'elpaca-after-init-hook #'my/load-custom-file 90)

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
  :init (savehist-mode))

;; Remembers cursor position in closed files
(use-package saveplace
  :ensure nil
  :init
  (save-place-mode 1))

(use-package recentf
  :ensure nil
  :custom
  (recentf-max-saved-items 200)
  :config
  (add-to-list 'recentf-exclude
               (concat "\\`" (regexp-quote no-littering-var-directory)))
  (add-to-list 'recentf-exclude
               (concat "\\`" (regexp-quote no-littering-etc-directory)))
  (recentf-mode 1))

(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides
   '((file (styles basic partial-completion)))))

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
  (("s-;" . embark-act))         ;; pick some comfortable binding
   ;;("s-m" . embark-dwim)        ;; good alternative: M-.
  :init
  ;; Optionally replace the key help with a completing-read interface
  (setq prefix-help-command #'embark-prefix-help-command)
  :config
  ;; Hide the mode line of the Embark live/completions buffers
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none)))))

;; https://www.matem.unam.mx/~omar/apropos-emacs.html#the-case-against-whics-key-a-polemic
;; TODO: worth reading over! https://github.com/minad/consult
(use-package consult
  :demand t
  :config
  (advice-add #'register-preview :override #'consult-register-window)
  (setq register-preview-delay 0.5
        xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref
        consult-narrow-key "<")
  (consult-customize
   consult-theme :preview-key '(:debounce 0.2 any)
   consult-ripgrep consult-git-grep consult-grep consult-man
   consult-bookmark consult-recent-file consult-xref
   consult-source-bookmark consult-source-file-register
   consult-source-recent-file consult-source-project-recent-file
   :preview-key '(:debounce 0.4 any)))

(use-package embark-consult
  :after (embark consult))

;; TODO: set up Corfu later
;; https://github.com/meatcar/emacs.d
;; https://github.com/minad/corfu
(use-package corfu
  :bind
  (("A-SPC" . completion-at-point)
   ("C-c SPC" . completion-at-point)
   :map corfu-map
   ([remap ignore] . corfu-quit)
   ("SPC" . corfu-insert-separator))
  :init
  (global-corfu-mode 1))

;; https://kristofferbalintona.me/posts/202203130102/
;; https://www.youtube.com/watch?v=Vx0bSKF4y78&t=768s
(use-package cape
  :demand t
  :bind ("C-c c" . cape-prefix-map)
  :init
  (dolist (capf '(cape-file cape-keyword cape-dabbrev))
    (remove-hook 'completion-at-point-functions capf))
  (add-hook 'completion-at-point-functions #'cape-file 90)
  (add-hook 'completion-at-point-functions #'cape-keyword 91)
  (add-hook 'completion-at-point-functions #'cape-dabbrev 92))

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

;;; ELDOC
;; Eldoc provides helpful inline documentation for functions and variables
;; in the minibuffer, enhancing the development experience. It can be particularly useful
;; in programming modes, as it helps you understand the context of functions as you type.
;; This package is built-in, so there's no need to fetch it separately.
;; The following line enables Eldoc globally for all buffers.
(use-package eldoc
  :ensure nil
  :custom
  (eldoc-idle-delay 0.3)
  ;; Show at most one echo-area line; s-h opens full documentation.
  (eldoc-echo-area-use-multiline-p nil)
  (eldoc-echo-area-display-truncation-message nil)
  :init
  (global-eldoc-mode 1))

;; TODO: consider using eldoc-box later
(use-package eldoc-box
  :commands eldoc-box-help-at-point
  :bind ("s-h" . eldoc-box-help-at-point))

;; LSP
(use-package eglot
  :ensure nil
  :defer t)

(use-package flymake
  :ensure nil)

;; Terminal

(use-package exec-path-from-shell
  :if (eq system-type 'darwin)
  :ensure (:wait t)
  :demand t
  :custom
  (exec-path-from-shell-shell-name "/opt/local/bin/fish")
  (exec-path-from-shell-arguments '("-l"))
  (exec-path-from-shell-variables '("PATH"))
  :config
  (exec-path-from-shell-initialize))

(use-package ghostel
  :commands ghostel

  :custom
  (ghostel-shell '("/opt/local/bin/fish" "--login" "--interactive"))
  (ghostel-initial-input-mode 'semi-char)
  (ghostel-shell-integration t)
  (ghostel-detect-password-prompts nil)
  (ghostel-enable-osc52 t)

  :bind
  (("C-x m" . ghostel)
   :map ghostel-semi-char-mode-map
   ("s-v" . ghostel-yank)
   :map ghostel-char-mode-map
   ("s-v" . ghostel-yank)))

(use-package ghostel-project
  :bind (:map project-prefix-map
         ("m" . ghostel-project)
         ("M" . ghostel-project-list-buffers))
  :config
  (add-to-list 'project-switch-commands '(ghostel-project "Ghostel") t)
  (add-to-list 'project-switch-commands '(ghostel-project-list-buffers "Ghostel buffers") t))

;; Clojure

(use-package clojure-mode :defer t)

(use-package cider :defer t
  :hook ((clojure-mode clojurescript-mode clojurec-mode) . cider-mode)
  :custom
  (cider-repl-display-help-banner nil)
  (cider-repl-pop-to-buffer-on-connect nil)
  (cider-save-file-on-load t)
  (cider-use-overlays t)
  (cider-overlays-use-font-lock t))


;; (use-package clj-refactor :defer t
;;   :after cider
;;   :hook (clojure-mode . clj-refactor-mode))

;;(use-package add-node-modules-path)

;; Version Control for Jujutsu
;;;; Version Control using Jujutsu

(use-package magit
  :commands (magit-status magit-dispatch))

(use-package transient :defer t)
(use-package with-editor :defer t)

(use-package vc-jj
  :after project)

;; https://blog.alarsyo.net/posts/2025/02/on-jujutsu-and-magit/#know-more-about-jj
(use-package majutsu
  :ensure (:host github :repo "0WD0/majutsu")
  :commands (majutsu majutsu-log majutsu-dispatch))

;; Janet
(use-package janet-mode
  :mode "\\.janet\\'")

;; GLSL
(use-package glsl-mode
  :mode ("\\.glsl\\'" "\\.vert\\'" "\\.frag\\'"))

;; Markdown
(use-package markdown-mode
  :mode ("\\.md\\'" . gfm-mode)
  :hook ((markdown-mode . visual-line-mode)
         (markdown-mode . visual-fill-column-mode))
  :custom
  (markdown-header-scaling t)
  (markdown-fontify-code-blocks-natively t)
  (markdown-max-image-size '(600 . 400))
  (markdown-hide-markup nil)
  (markdown-command "pandoc"))

(use-package visual-fill-column
  :custom
  (visual-fill-column-width 90)
  (visual-fill-column-center-text t))

;; Avy
(defun my/avy-goto-delimiter ()
  (interactive)
  (avy-jump "[][(){}\"]"))

(use-package avy
  :init
  (avy-setup-default)
  :bind
  (("s-a" . 'avy-goto-char-timer)
   ("s-s" . my/avy-goto-delimiter))
  :custom
  (avy-timeout-seconds 0.8))

;; Helpful
(use-package helpful
  :commands (helpful-at-point helpful-callable helpful-variable
                             helpful-key helpful-command))

;; Can allow editing grep results in collected buffer
(use-package grep
  :ensure nil
  :defer t
  :bind (:map grep-mode-map
              ("e" . grep-change-to-grep-edit-mode)))

;;;; Keybinds

;; http://xahlee.info/emacs/emacs/emacs_keybinding_list.html
(defun remove-alt-default-bindings ()
  (let ((alt-keys
         '("A-SPC" "A-!" "A-$" "A-+" "A--" "A-<" "A->" "A-?" "A-C" "A-E"
           "A-L" "A-P" "A-R" "A-S" "A-T" "A-Y" "A-[" "A-]" "A-c" "A-m"
           "A-o" "A-u" "A-x" "A-{" "A-|" "A-}")))
    (dolist (key-str alt-keys)
      (let ((key (condition-case nil (kbd key-str) (error nil))))
        (when key
          (when (commandp (lookup-key (current-global-map) key))
            (global-unset-key key))
          (when (boundp 'key-translation-map)
            (define-key key-translation-map key nil))
          (when (boundp 'function-key-map)
            (define-key function-key-map key nil))
          (when (boundp 'local-function-key-map)
            (define-key local-function-key-map key nil))
          (when (boundp 'input-decode-map)
            (define-key input-decode-map key nil)))))
    (message "Remove Default Alt Bindings: %d" (length alt-keys))))

;; macOS input
(when (eq system-type 'darwin)
  (setq ns-right-option-modifier 'super
        ns-right-control-modifier 'alt)
  (remove-alt-default-bindings))

;; Great Smartparens guide: 
;; https://ebzzry.com/en/emacs-pairs/
(use-package smartparens
  :preface
  (defun my/sp-wrap-double-quote ()
    "Wrap using Smartparens double quotes."
    (interactive)
    (require 'smartparens-config)
    (sp-wrap-with-pair "\""))

  (defvar my/sp-wrap-menu-items
    '((?s "square" sp-wrap-square)
      (?c "curly" sp-wrap-curly)
      (?r "round" sp-wrap-round)
      (?g "string" my/sp-wrap-double-quote))
    "Single-key Smartparens wrapping menu entries.")

  (defun my/sp-wrap-menu--render ()
    "Render the wrapping choices for the selected window."
    (let* ((cell-width 25)
           (columns (max 1 (min 5 (/ (window-body-width) cell-width)))))
      (string-trim-right
       (mapconcat
        #'identity
        (cl-loop
         for (key label _) in my/sp-wrap-menu-items
         for index from 0
         collect
         (concat
          (propertize (format "%-8s" (char-to-string key))
                      'face 'font-lock-constant-face)
          (propertize " → " 'face 'font-lock-comment-face)
          (propertize (format "%-13s" label)
                      'face 'font-lock-function-name-face)
          (if (= (1- columns) (mod index columns)) "\n" " ")))
        ""))))

  (defun my/sp-wrap-menu--read ()
    "Read one wrapping key.  C-g cancels."
    (read-char-choice
     (concat (my/sp-wrap-menu--render) "\nWrap with: ")
     (mapcar #'car my/sp-wrap-menu-items)))

  (defun my/sp-wrap-menu (&optional arg)
    "Wrap the active region or sexp, passing prefix ARG to Smartparens."
    (interactive "P")
    (require 'smartparens-config)
    (let* ((key (my/sp-wrap-menu--read))
           (command (nth 2 (assq key my/sp-wrap-menu-items))))
      (unless (commandp command)
        (user-error "No Smartparens wrapper for %c" key))
      (let ((current-prefix-arg arg))
        (call-interactively command))))
  :hook
  ((prog-mode . smartparens-mode)
   (text-mode . smartparens-mode))
  :bind
  (("C-c w" . my/sp-wrap-menu)
   ;; Traversal
   ("A-l" . sp-forward-sexp)
   ("A-k" . sp-backward-sexp)
   ("A-j" . sp-beginning-of-sexp)
   ("A-;" . sp-end-of-sexp)
   ("A-u" . sp-backward-down-sexp)
   ("A-i" . sp-down-sexp)
   ("A-o" . sp-backward-up-sexp)
   ("A-p" . sp-up-sexp)
   ("A-n" . sp-previous-sexp)
   ("A-m" . sp-next-sexp)
   ;("A-" . sp-up-sexp)
   ;("A-" . sp-backward-up-sexp)
   ;; Mutation
   ("A-r" . sp-splice-sexp)
   ("A-e" . sp-unwrap-sexp)
   ("A-w" . sp-rewrap-sexp)
   ("A-f" . sp-forward-slurp-sexp)
   ("A-d" . sp-backward-slurp-sexp)
   ("A-s" . sp-forward-barf-sexp)
   ("A-a" . sp-backward-barf-sexp))
  :config
  (require 'smartparens-config))




;; Unused Binds
; ("A-l" . sp-beginning-of-sexp)
; ("A-;" . sp-end-of-sexp)
; ("A-m" . sp-next-sexp)
; ("A-n" . sp-previous-sexp)
; ("A-t" . sp-backward-unwrap-sexp)
; ("A-v" . sp-kill-sexp)
; ("A-c" . sp-backward-kill-sexp)
; ("A-x" . sp-kill-hybrid-sexp)
; ("A-p" . sp-forward-symbol)
; ("A-o" . sp-backward-symbol)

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
      ("f" eglot-format-buffer))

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

    (my/defleader-prefix "dev"
      ("i" consult-imenu)
      ("o" consult-outline)
      ("j" majutsu-diff-dwim)
      ("J" majutsu-log)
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
      ("w" consult-buffer-other-window)
      ("f" consult-buffer-other-frame))

    (my/defleader-prefix "tools"
      ("t" ghostel)
      ("p" ghostel-project-new)
      ("a" ghostel-project))

    (my/defleader-prefix "project"
      ("p" project-switch-project)
      ("f" project-find-file)
      ("d" project-dired)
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
     ;; Traversal
     '("b" . meow-back-word)
     '("B" . meow-back-symbol)
     '("e" . meow-next-word)
     '("E" . meow-next-symbol)
     '("f" . meow-find)
     '("F" . meow-visit)
     '("n" . meow-search)
     ;; Negate & Reverse
     '("-" . negative-argument)
     '(";" . meow-reverse)
     ;; Making Regions
     '("," . meow-inner-of-thing)
     '("." . meow-bounds-of-thing)
     '("[" . meow-beginning-of-thing)
     '("]" . meow-end-of-thing)
     '("m" . meow-join)
     '("o" . meow-block)
     '("O" . meow-to-block)
     ;; Using Regions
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
     '("c" . comment-dwim)
     '("r" . meow-change)
     '("R" . meow-replace)
     '("/" . meow-last-buffer)
     '("s" . my/sp-wrap-menu)
     '("v" . meow-kill)
     '("u" . meow-undo)
     '("w" . meow-mark-word)
     '("W" . meow-mark-symbol)
     '("x" . meow-line)
     '("X" . meow-goto-line)
     '("'" . repeat)
     '("<escape>" . ignore)))
  (meow-setup)
  (add-hook 'ghostel-mode-hook
          (lambda ()
            (meow-mode -1)))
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
  (show-paren-mode 1)
  (delete-selection-mode 1)
  :custom
  (show-paren-delay 0.0)
  (line-spacing 1)
  (x-underline-at-descent-line nil)
  (indicate-buffer-boundaries 'left)
  (display-line-numbers-width 3))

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
  :config
  (setq dashboard-items '((projects  . 6)
			  (registers . 6)
			  (recents   . 15)
                          (bookmarks . 15)))
  (setq dashboard-display-icons-p t)
  (setq dashboard-icon-type 'nerd-icons)
  (setq dashboard-set-heading-icons t)
  (setq dashboard-set-file-icons t)
  (add-hook 'server-after-make-frame-hook 'dashboard-open)
  (setq initial-buffer-choice 'dashboard-open)
  (add-hook 'elpaca-after-init-hook #'dashboard-insert-startupify-lists)
  (add-hook 'elpaca-after-init-hook #'dashboard-initialize)
  (dashboard-setup-startup-hook))

;;;; Themes

(setq modus-themes-italic-constructs t)

(load-theme 'modus-vivendi-tinted t)

(use-package nerd-icons)

(use-package nerd-icons-completion
  :after (marginalia nerd-icons)
  :demand t
  :config
  (add-hook 'marginalia-mode-hook
            #'nerd-icons-completion-marginalia-setup)
  (nerd-icons-completion-marginalia-setup))

(use-package nerd-icons-corfu
  :after corfu
  :config
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

;;;; Fonts

(setq inhibit-compacting-font-caches t)

(defvar my/default-font-height 180)

(defun my-set-font-size (&optional frame)
  "Set font size for FRAME."
  (let ((frame (or frame (selected-frame))))
    (when (display-graphic-p frame)
      (set-face-attribute 'default frame :height my/default-font-height))))

(add-hook 'after-make-frame-functions #'my-set-font-size)

(when (display-graphic-p)
  (my-set-font-size))

;;;; File Management

(use-package files
  :ensure nil
  :custom
  (backup-by-copying t)
  (version-control t)
  (kept-new-versions 6)
  (kept-old-versions 2)
  (delete-old-versions t)
  (vc-make-backup-files t)
  (delete-by-moving-to-trash t))

(use-package consult-dir
  :bind (("C-x C-d" . consult-dir)
	 :map vertico-map
         ("C-x C-d" . consult-dir)
         ("C-x C-j" . consult-dir-jump-file)))

(use-package autorevert
  :ensure nil
  :init
  (global-auto-revert-mode 1)
  :custom
  ;; Some systems don't do file notifications well: https://todo.sr.ht/~ashton314/emacs-bedrock/11
  ;(auto-revert-avoid-polling t)
  (auto-revert-avoid-polling nil)
  (auto-revert-interval 5)
  (auto-revert-check-vc-info t))

;;;; Garbage Collector Magic Hack
(use-package gcmh
  :config
  (gcmh-mode t))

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

(use-package ediff
  :ensure nil
  :custom
  (ediff-window-setup-function 'ediff-setup-windows-plain))  ; Ediff uses the existing frame

(use-package difftastic
  :defer t)

(use-package prog-mode
  :ensure nil
  :hook
  (prog-mode . display-line-numbers-mode))

(use-package text-mode
  :ensure nil
  :hook
  (text-mode . visual-line-mode))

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
  (show-trailing-whitespace nil))

;;;; TODO

;; Magit

;; Magit-Todos

;; Magit-Delta

;; Diff-hl

;; Anzu
