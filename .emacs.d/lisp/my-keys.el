;;; my-keys.el --- Centralized personal keybindings  -*- lexical-binding: t; -*-

;;; Commentary:
;; Single source of truth for personal keybindings across global, leader,
;; modal, project, and mode-local keymaps, using native Emacs keymap forms.
;;
;; Package installation, autoloads, hooks, and behavioral configuration remain
;; in `init.el'.  Self-contained custom modes (such as `my-home-mode-map' in
;; `lisp/my-home.el') keep their keymaps alongside their implementations.

;;; Code:

(require 'cl-lib)

(defvar consult--customize-alist)
(defvar embark-transformer-alist)
(defvar embark--prompter-history)
(defvar corfu-map)
(defvar corfu-popupinfo-map)
(defvar dirvish-mode-map)
(defvar flymake-mode-map)
(defvar flymake-show-diagnostics-at-end-of-line)
(defvar ghostel-char-mode-map)
(defvar ghostel-semi-char-mode-map)
(defvar isearch-mode-map)
(defvar jinx-mode-map)
(defvar meow-char-thing-table)
(defvar my/dirvish--hint-tiers-cache)
(defvar project-prefix-map)
(defvar project-switch-commands)
(defvar symex-editing-mode-map)
(defvar symex-ide-mode)

(declare-function consult-completion-in-region "consult" (start end table predicate))
(declare-function corfu-complete "corfu" ())
(declare-function embark--formatted-bindings "embark" (keymap &optional nested))
(declare-function flymake-start "flymake" (&optional deferred force))
(declare-function embark--with-category "embark" (category candidates))
(declare-function meow-insert "meow-command" ())
(declare-function meow-leader-define-key "meow-helpers" (&rest keybinds))
(declare-function meow-motion-define-key "meow-helpers" (&rest keybinds))
(declare-function meow-normal-define-key "meow-helpers" (&rest keybinds))
(declare-function meow-thing-register "meow-thing" (thing inner bounds))
(declare-function windmove-default-keybindings "windmove" (&optional modifier))

;;;; Discovery & Editing Helpers

(defun my/keys--command-doc (cmd)
  "Return the first summary line of CMD's docstring without loading autoloads."
  (when (and (symbolp cmd) (fboundp cmd))
    (let* ((fn (ignore-errors (indirect-function cmd)))
           (raw (when (or (not (autoloadp fn)) (nth 2 fn))
                  (ignore-errors (documentation cmd t)))))
      (when (and (stringp raw) (not (string-empty-p raw)))
        (let ((clean (if (string-match "\\`\\(?:This function has .+ advice:.*\n\\)+" raw)
                         (substring raw (match-end 0))
                       raw)))
          (car (split-string (string-trim-left clean) "\n" t)))))))

(defun my/keys--format-candidates (keymap)
  "Return completion alist for KEYMAP with searchable command descriptions.
Each element has the form (DISPLAY-CANDIDATE . ITEM), where ITEM is the
entry from `embark--formatted-bindings'.  Candidate strings carry the
`embark-command' text property so `embark-act' continues to work."
  (require 'embark)
  (when-let* ((items (car (embark--formatted-bindings keymap))))
    (let* ((key-w (cl-loop for item in items
                           maximize (length (nth 4 item))))
           (name-w (min 36 (max 16 (cl-loop for item in items
                                            maximize (length (nth 1 item)))))))
      (cl-loop for item in items
               for (_formatted name cmd _key desc) = item
               for doc = (my/keys--command-doc cmd)
               for key-col = (propertize desc 'face 'embark-keybinding)
               for key-pad = (make-string (max 1 (- key-w (length desc) -2)) ?\s)
               for doc-part = (when doc
                                (concat (make-string (max 2 (- name-w (length name) -2)) ?\s)
                                        (propertize doc 'face 'completions-annotations)))
               for cand = (propertize (concat key-col key-pad name (or doc-part ""))
                                      'embark-command cmd)
               collect (cons cand item)))))

(defun my/keys--search-keymap (keymap &optional prompt)
  "Search and execute a command in KEYMAP by key, name, or description."
  (require 'embark)
  (let ((candidates (my/keys--format-candidates keymap)))
    (unless candidates
      (user-error "No bindings in keymap"))
    (let ((choice (completing-read
                   (or prompt "Command: ")
                   (embark--with-category 'my-keybinding candidates)
                   nil t nil 'embark--prompter-history)))
      (pcase (assoc choice candidates)
        (`(,_cand ,_formatted ,_name ,cmd ,key ,_desc)
         (when (and (vectorp key) (> (length key) 0))
           (setq last-command-event (aref key (1- (length key)))))
         (call-interactively cmd))))))

(with-eval-after-load 'embark
  (add-to-list 'embark-transformer-alist
               '(my-keybinding . embark--keybinding-command)))

(defun my/leader-bindings ()
  "Search and execute commands in the Meow leader map (`mode-specific-map')."
  (interactive)
  (my/keys--search-keymap mode-specific-map "Leader command (SPC): "))

(defun my/local-bindings (&optional global)
  "Search active local/minor-mode keybindings by key, name, or description.
With prefix argument GLOBAL (`C-u'), include `global-map' as well."
  (interactive "P")
  (let ((all-maps (current-active-maps t)))
    (my/keys--search-keymap
     (make-composed-keymap (if global all-maps (remq global-map all-maps)))
     (if global "All bindings: " "Local bindings: "))))

(defun my/all-bindings ()
  "Search and execute all active keybindings, including `global-map'."
  (interactive)
  (my/local-bindings t))

(defun my/keymap-bindings (keymap-sym)
  "Search and execute bindings in KEYMAP-SYM by key, name, or description."
  (interactive
   (list
    (intern
     (completing-read
      "Keymap: "
      (cl-loop for x being the symbols
               when (and (boundp x) (keymapp (symbol-value x)))
               collect (symbol-name x))
      nil t nil 'variable-name-history
      (let ((major-mode-map (concat (symbol-name major-mode) "-map")))
        (when (intern-soft major-mode-map) major-mode-map))))))
  (my/keys--search-keymap (symbol-value keymap-sym)
                          (format "%s: " keymap-sym)))

(defun my/open-keys-file ()
  "Open the central keybindings file `lisp/my-keys.el'."
  (interactive)
  (find-file (expand-file-name "lisp/my-keys.el" user-emacs-directory)))

;;;; Global Bindings

;; Completion, Embark, Docs, Terminal, Avy, Helpful, Symex
(keymap-global-set "A-SPC"   'completion-at-point)
(keymap-global-set "s-;"     'embark-act)
(keymap-global-set "s-m"     'embark-dwim)
(keymap-global-set "s-h"     'eldoc-box-help-at-point)
(keymap-global-set "C-x m"   'consult-ghostel)
(keymap-global-set "s-a"     'avy-goto-char-timer)
(keymap-global-set "s-s"     'my/avy-goto-delimiter)
(keymap-global-set "C-h C-d" 'helpful-at-point)
;; Uses Right-Control + `;' (preserves `s-;' for `embark-act').
(keymap-global-set "A-;"     'my/symex-enter)

;; Super + arrow keys for directional window navigation
(windmove-default-keybindings 'super)

;;;; Command Remappings

;; Consult
(keymap-global-set "<remap> <switch-to-buffer>"              'consult-buffer)
(keymap-global-set "<remap> <switch-to-buffer-other-window>" 'consult-buffer-other-window)
(keymap-global-set "<remap> <switch-to-buffer-other-frame>"  'consult-buffer-other-frame)
(keymap-global-set "<remap> <project-switch-to-buffer>"      'consult-project-buffer)
(keymap-global-set "<remap> <bookmark-jump>"                 'consult-bookmark)
(keymap-global-set "<remap> <yank-pop>"                      'consult-yank-pop)
(keymap-global-set "<remap> <goto-line>"                     'consult-goto-line)
(keymap-global-set "<remap> <imenu>"                         'consult-imenu)

;; Helpful
(keymap-global-set "<remap> <describe-function>" 'helpful-callable)
(keymap-global-set "<remap> <describe-variable>" 'helpful-variable)
(keymap-global-set "<remap> <describe-key>"      'helpful-key)
(keymap-global-set "<remap> <describe-command>"  'helpful-command)

;;;; Project Bindings

(defconst my/project-actions
  '(("d" project-dired                "Dirvish"         :replace project-find-dir)
    ("o" project-overview             "Overview")
    ("O" project-any-command          "Other")
    ("j" majutsu                      "Majutsu")
    ("m" consult-ghostel-project      "Ghostel")
    ("M" ghostel-project-list-buffers "Ghostel buffers")
    ("n" my-notes-find                "Notes")
    ("N" my-notes-ripgrep             "Search notes")
    ("h" my-notes-find-heading        "Note headings"))
  "Custom `project-prefix-map' and `project-switch-commands' entries.
Each entry has the form (KEY COMMAND LABEL [:replace OLD-COMMAND]).")

(defun my/keys--apply-project-actions ()
  "Sync `my/project-actions' into `project-prefix-map' and switch commands."
  (dolist (spec my/project-actions)
    (pcase-let* ((`(,key ,cmd ,label . ,plist) spec)
                 (old (plist-get plist :replace)))
      (keymap-set project-prefix-map key cmd)
      (cond
       ((and old (assq old project-switch-commands))
        (setq project-switch-commands
              (mapcar (lambda (entry)
                        (if (eq (car entry) old)
                            (list cmd label (string-to-char key))
                          entry))
                      project-switch-commands)))
       ((not (assq cmd project-switch-commands))
        (add-to-list 'project-switch-commands (list cmd label) t))))))

(with-eval-after-load 'project
  (my/keys--apply-project-actions))

;;;; Wrapping Map

;; Bound on `s' in Meow Normal state (intentionally not on `C-c w', which
;; belongs to `my/leader-windows-map' in `mode-specific-map').
(defvar-keymap my/wrap-map
  :doc "Wrap region or N sexps via `insert-pair', or unwrap via `delete-pair'."
  :prefix 'my/wrap-map
  "("  'insert-pair
  "["  'insert-pair
  "{"  'insert-pair
  "<"  'insert-pair
  "\"" 'insert-pair
  "'"  'insert-pair
  "`"  'insert-pair
  "u"  'delete-pair)

;;;; Meow Leader Maps (mode-specific-map: C-c / SPC)

(defvar-keymap my/leader-active-buffer-map
  :prefix 'my/leader-active-buffer-map
  "s" 'replace-string
  "w" 'delete-trailing-whitespace
  "i" 'indent-region)

(defvar-keymap my/leader-eglot-map
  :prefix 'my/leader-eglot-map
  "s" 'eglot
  "q" 'eglot-shutdown
  "a" 'eglot-code-actions
  "r" 'eglot-rename
  "f" 'eglot-format-buffer
  "d" 'consult-flymake
  "D" 'flymake-show-project-diagnostics
  "t" 'my/flymake-toggle-inline-diagnostics)

(defvar-keymap my/leader-cider-map
  :prefix 'my/leader-cider-map
  ;; connection/session
  "j" 'cider-jack-in
  "J" 'cider-jack-in-cljs
  "c" 'cider-connect-clj
  "C" 'cider-connect-cljs
  "q" 'cider-quit
  "r" 'cider-restart
  "s" 'sesman-browser
  ;; eval/load
  "e" 'cider-eval-defun-at-point
  "E" 'cider-eval-last-sexp
  "b" 'cider-eval-buffer
  "l" 'cider-load-buffer
  "R" 'cider-eval-region
  "p" 'cider-pprint-eval-defun-at-point
  "i" 'cider-inspect-last-result
  ;; repl
  "z" 'cider-switch-to-repl-buffer
  "Z" 'cider-switch-to-last-clojure-buffer
  "x" 'my/cider-clear-repl
  "n" 'cider-repl-set-ns
  ;; navigation/docs
  "." 'cider-find-var
  "," 'cider-pop-back
  "d" 'cider-doc
  "D" 'cider-clojuredocs
  "a" 'cider-apropos
  ;; tests/debug
  "t" 'cider-test-run-test
  "T" 'cider-test-run-ns-tests
  "P" 'cider-test-run-project-tests
  "F" 'cider-test-rerun-failed-tests
  "g" 'cider-debug-defun-at-point
  ;; refresh/format
  "u" 'cider-ns-refresh
  "f" 'cider-format-buffer)

(defvar-keymap my/leader-hunks-map
  :prefix 'my/leader-hunks-map
  "n" 'diff-hl-next-hunk
  "p" 'diff-hl-previous-hunk
  "h" 'diff-hl-show-hunk
  "r" 'diff-hl-revert-hunk
  "u" 'my/diff-hl-update)

(defvar-keymap my/leader-dev-map
  :prefix 'my/leader-dev-map
  "i" 'consult-imenu
  "o" 'consult-outline
  "j" 'majutsu
  "J" 'majutsu-log
  "d" 'vc-diff            ; current file diff via vc-jj (async)
  "D" 'vc-root-diff       ; full workspace diff via vc-jj (async)
  "E" 'majutsu-ediff      ; 2/3-way visual diff & conflict resolution
  "a" 'vc-annotate        ; blame via vc-jj
  "B" 'difftastic-buffers
  "h" 'my/leader-hunks-map
  "e" 'my/leader-eglot-map
  "c" 'my/leader-cider-map)

(defvar-keymap my/leader-files-map
  :prefix 'my/leader-files-map
  "f" 'find-file
  "r" 'consult-recent-file
  "c" 'cape-file
  "R" 'rename-visited-file
  "d" 'dired-jump
  "X" 'delete-file
  "s" 'save-buffer)

(defvar-keymap my/leader-buffers-map
  :prefix 'my/leader-buffers-map
  "b" 'consult-buffer
  "h" 'my-home
  "X" 'kill-buffer
  "R" 'revert-buffer
  "s" 'scratch-buffer
  "i" 'ibuffer)

(defvar-keymap my/leader-windows-map
  :prefix 'my/leader-windows-map
  "h" 'windmove-left
  "j" 'windmove-down
  "k" 'windmove-up
  "l" 'windmove-right
  "v" 'split-window-right
  "s" 'split-window-below
  "X" 'delete-window
  "O" 'delete-other-windows
  "=" 'balance-windows
  "t" 'window-layout-transpose
  "u" 'winner-undo
  "r" 'winner-redo
  "w" 'consult-buffer-other-window
  "f" 'consult-buffer-other-frame)

(defvar-keymap my/leader-tools-map
  :prefix 'my/leader-tools-map
  "t" 'consult-ghostel
  "p" 'ghostel-project-new
  "a" 'consult-ghostel-project
  "s" 'consult-ghostel-status
  "n" 'ghostel-status-next)

(defvar-keymap my/leader-project-map
  :prefix 'my/leader-project-map
  "h" 'my-home
  "p" 'project-switch-project
  "a" 'project-remember-project
  "A" 'project-remember-projects-under
  "D" 'project-forget-project
  "f" 'project-find-file
  "o" 'project-overview
  "n" 'my-notes-find
  "N" 'my-notes-ripgrep
  "d" 'project-dired
  "j" 'majutsu
  "t" 'ghostel-project-new
  "b" 'consult-project-buffer)

(defvar-keymap my/leader-notes-map
  :prefix 'my/leader-notes-map
  "f" 'my-notes-find
  "h" 'my-notes-find-heading
  "s" 'my-notes-ripgrep
  "l" 'my-notes-insert-link
  "L" 'my-notes-insert-heading-link
  "o" 'markdown-follow-thing-at-point
  "b" 'my-notes-backlinks
  "x" 'markdown-toggle-gfm-checkbox
  "d" 'markdown-do
  "t" 'my/markdown-toggle-table
  "w" 'my/markdown-wide-mode
  "u" 'markdown-toggle-url-hiding
  "m" 'markdown-toggle-markup-hiding
  "i" 'markdown-toggle-inline-images
  "a" 'my/jinx-add-word
  "c" 'jinx-correct
  "]" 'jinx-next
  "[" 'jinx-previous)

(defvar-keymap my/leader-search-map
  :prefix 'my/leader-search-map
  "s" 'consult-ripgrep
  "l" 'consult-line
  "L" 'consult-line-multi
  "d" 'xref-find-definitions
  "r" 'xref-find-references
  "b" 'xref-go-back)

(defvar-keymap my/leader-narrow-map
  :prefix 'my/leader-narrow-map
  "r" 'narrow-to-region
  "f" 'narrow-to-defun
  "w" 'widen)

(defvar-keymap my/leader-help-map
  :prefix 'my/leader-help-map
  "h" 'helpful-at-point
  "k" 'my/local-bindings           ; local/minor-mode bindings (C-u for global)
  "K" 'my/all-bindings             ; all active + global bindings
  "l" 'my/leader-bindings          ; flattened SPC / C-c leader tree
  "m" 'my/keymap-bindings          ; inspect any loaded keymap by name
  "w" 'where-is
  "e" 'my/open-keys-file)

;; Direct `mode-specific-map' (`C-c') bindings live alongside Meow leader keys
;; because `meow-leader-define-key' binds into `mode-specific-map' as well.
(keymap-set mode-specific-map "SPC" 'my/complete-at-point)
(keymap-set mode-specific-map "c"   'cape-prefix-map)

;;;; Meow States (Leader / Motion / Normal)

(defun my/keys--quote-bounds (delimiter inner)
  "Find a DELIMITER pair enclosing point or the active region on this line.
With INNER non-nil, exclude the quotes and return nil for an empty pair.
Match literal characters independently of the major mode's string syntax."
  (save-match-data
    (save-excursion
      (let* ((region (use-region-p))
             (beg (if region (region-beginning) (point)))
             (end (if region (region-end) (1+ (point))))
             (bol (line-beginning-position))
             (eol (line-end-position))
             (token (char-to-string delimiter))
             open close)
        ;; Pair from the left so the gap between two strings never matches.
        (goto-char bol)
        (while (and (not close) (search-forward token eol t))
          (let ((pos (1- (point))))
            (unless (or (save-excursion
                          (goto-char pos)
                          (cl-oddp (skip-chars-backward "\\\\" bol)))
                        ;; Ignore apostrophes inside words such as don't.
                        (and (eq delimiter ?') (> pos bol)
                             (save-excursion
                               (goto-char (1- pos))
                               (looking-at-p "[[:alnum:]]'[[:alnum:]]"))))
              (cond ((null open) (setq open pos))
                    ((< pos beg) (setq open nil))
                    (t (setq close pos))))))
        (when (and close (<= open beg) (<= end (1+ close)))
          (if inner
              (when (< (1+ open) close) (cons (1+ open) close))
            (cons open (1+ close))))))))

(defun my/keys--register-quote-things ()
  "Add literal quote selectors alongside Meow's syntax-aware string object."
  ;; Clear the old double-quote shortcut and help entry on reload.
  (when (eq (alist-get ?\" meow-char-thing-table) 'double-quote)
    (setf (alist-get ?\" meow-char-thing-table nil t) nil))
  (dolist (entry '((?' . single-quote)
                   ;; (?\" . double-quote)
                   (?` . backtick)))
    (let ((delimiter (car entry))
          (thing (cdr entry)))
      (meow-thing-register thing
                           (lambda () (my/keys--quote-bounds delimiter t))
                           (lambda () (my/keys--quote-bounds delimiter nil)))
      (setf (alist-get delimiter meow-char-thing-table) thing))))

(defun my/keys-setup-meow ()
  "Configure Meow leader, motion, and normal state keybindings."
  (my/keys--register-quote-things)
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
   '(";" . avy-goto-line)
   '(":" . comment-dwim)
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

(with-eval-after-load 'meow
  (my/keys-setup-meow))

;;;; Completion & Search

(defun my/complete-at-point ()
  "Complete via the minibuffer in Meow Normal, entering Insert on success.
In other states use ordinary `completion-at-point'."
  (interactive)
  (if (or (not (bound-and-true-p meow-normal-mode))
          (bound-and-true-p meow--temp-normal))
      (call-interactively #'completion-at-point)
    (unless (bound-and-true-p vertico-mode)
      (user-error "Enable Vertico for Normal-mode completion"))
    (require 'consult)
    ;; A provider can return a non-nil value without completing a region.
    ;; Only transition after Consult has finished, including the exit callback.
    (let* (completed
           (completion-cycle-threshold nil)
           (consult--customize-alist
            (cons '(consult-completion-in-region :require-match t :preview-key nil)
                  consult--customize-alist))
           (completion-in-region-function
            (lambda (start end table predicate)
              (setq completed
                    (consult-completion-in-region start end table predicate)))))
      (completion-at-point)
      (when completed
        ;; Keep point where the provider left it.  Meow otherwise moves to
        ;; the beginning of an active selection on entry to Insert.
        (deactivate-mark t)
        (meow-insert)))))

(with-eval-after-load 'corfu
  ;; Preserve Corfu's remapping of C-c SPC during an existing completion.
  (define-key corfu-map [remap my/complete-at-point] #'corfu-complete)
  (keymap-set corfu-map "SPC" 'corfu-insert-separator))

(with-eval-after-load 'corfu-popupinfo
  (keymap-set corfu-popupinfo-map "M-d" 'corfu-popupinfo-toggle)
  (keymap-set corfu-popupinfo-map "M-p" 'corfu-popupinfo-scroll-down)
  (keymap-set corfu-popupinfo-map "M-n" 'corfu-popupinfo-scroll-up))

(with-eval-after-load 'isearch
  (keymap-set isearch-mode-map "C-'" 'avy-isearch))

;;;; Repeat Maps

;; Explicit non-destructive repeat maps matching personal leader keys.
;; Overrides `diff-hl''s built-in repeat map (where `n' is `diff-hl-revert-hunk')
;; and `winner''s default arrow-only repeat map.
(defvar-keymap my/hunks-repeat-map
  :doc "Non-destructive repeat map for `diff-hl' navigation (`SPC d h n/p/h')."
  :repeat t
  "n" 'diff-hl-next-hunk
  "p" 'diff-hl-previous-hunk
  "h" 'diff-hl-show-hunk)

(with-eval-after-load 'diff-hl
  (dolist (cmd '(diff-hl-next-hunk diff-hl-previous-hunk diff-hl-show-hunk))
    (put cmd 'repeat-map 'my/hunks-repeat-map))
  (put 'diff-hl-revert-hunk 'repeat-map nil))

(defvar-keymap my/winner-repeat-map
  :doc "Repeat map for `winner' window history (`SPC w u/r')."
  :repeat t
  "u" 'winner-undo
  "r" 'winner-redo)

(with-eval-after-load 'winner
  (dolist (cmd '(winner-undo winner-redo))
    (put cmd 'repeat-map 'my/winner-repeat-map)))

;;;; Diagnostics & Writing

(defun my/flymake-toggle-inline-diagnostics ()
  "Toggle end-of-line Flymake messages in this buffer, keeping margin markers."
  (interactive)
  (unless (bound-and-true-p flymake-mode)
    (user-error "Flymake is inactive in this buffer"))
  (if flymake-show-diagnostics-at-end-of-line
      (progn
        (setq-local flymake-show-diagnostics-at-end-of-line nil)
        ;; Flymake skips cleanup of existing summaries when display is off.
        (save-restriction
          (widen)
          (remove-overlays nil nil 'flymake--eol-overlay t))
        (message "Inline diagnostics hidden"))
    (kill-local-variable 'flymake-show-diagnostics-at-end-of-line)
    (unless flymake-show-diagnostics-at-end-of-line
      (setq-local flymake-show-diagnostics-at-end-of-line 'short))
    (flymake-start)
    (message "Inline diagnostics shown")))

(with-eval-after-load 'flymake
  (keymap-set flymake-mode-map "M-n" 'flymake-goto-next-error)
  (keymap-set flymake-mode-map "M-p" 'flymake-goto-prev-error))

(with-eval-after-load 'jinx
  (keymap-set jinx-mode-map "<remap> <ispell-word>" 'jinx-correct)
  (keymap-set jinx-mode-map "C-M-$"                 'jinx-languages))

;;;; Terminal

(with-eval-after-load 'ghostel
  (keymap-set ghostel-semi-char-mode-map "s-v" 'ghostel-yank)
  (keymap-set ghostel-char-mode-map      "s-v" 'ghostel-yank))

;;;; Dired & Dirvish

(defun my/keys-setup-dirvish ()
  "Apply personal keybindings to `dirvish-mode-map'."
  ;; Navigation (pairs with Meow motion's j/k)
  (keymap-set dirvish-mode-map "h"         'dired-up-directory)
  (keymap-set dirvish-mode-map "l"         'dired-find-file)
  (keymap-set dirvish-mode-map ";"         'my/dirvish-jump)
  (keymap-set dirvish-mode-map "TAB"       'dirvish-subtree-toggle)
  (keymap-set dirvish-mode-map "<backtab>" 'dirvish-subtree-remove)
  ;; File creation, inline edit, search & view
  (keymap-set dirvish-mode-map "."         'dired-create-empty-file)
  (keymap-set dirvish-mode-map "e"         'wdired-change-to-wdired-mode)
  (keymap-set dirvish-mode-map "U"         'my/dirvish-unmark-all)
  (keymap-set dirvish-mode-map "M-U"       'my/dirvish-unmark-all-buffers)
  (keymap-set dirvish-mode-map "/"         'dirvish-narrow)
  (keymap-set dirvish-mode-map "F"         'dirvish-fd)
  (keymap-set dirvish-mode-map "V"         'dirvish-layout-toggle)
  (keymap-set dirvish-mode-map "M-l"       'dirvish-layout-switch)
  (keymap-set dirvish-mode-map "M-o"       'dired-omit-mode)
  ;; Discoverable Transient menus
  (keymap-set dirvish-mode-map "?"         'my/dirvish-menu)
  (keymap-set dirvish-mode-map "a"         'dirvish-setup-menu)
  (keymap-set dirvish-mode-map "s"         'dirvish-quicksort)
  (keymap-set dirvish-mode-map "*"         'dirvish-mark-menu)
  (keymap-set dirvish-mode-map "y"         'dirvish-yank-menu)
  (keymap-set dirvish-mode-map "w"         'dirvish-file-info-menu)
  (setq my/dirvish--hint-tiers-cache nil))

(with-eval-after-load 'dirvish
  (my/keys-setup-dirvish))

;;;; Structural Editing (Symex)

(with-eval-after-load 'symex
  ;; Prevent unbound printable keys from inserting text while Meow is paused.
  (keymap-set symex-editing-mode-map "<remap> <self-insert-command>" 'ignore)
  (keymap-set symex-editing-mode-map "?" 'my/symex-help))

(defun my/keys-setup-symex-ide ()
  "Preserve global `s-;' (`embark-act') after `symex-ide-mode' binds its keys."
  (when (bound-and-true-p symex-ide-mode)
    (keymap-unset symex-editing-mode-map "s-;" t)))

(add-hook 'symex-ide-mode-hook #'my/keys-setup-symex-ide)
(when (bound-and-true-p symex-ide-mode)
  (my/keys-setup-symex-ide))

(provide 'my-keys)
;;; my-keys.el ends here
