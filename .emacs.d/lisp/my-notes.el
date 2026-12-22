;;; my-notes.el --- Per-project Markdown notes workflow  -*- lexical-binding: t; -*-

;;; Commentary:
;; Lightweight, Obsidian-inspired ergonomics for interconnected Markdown notes
;; nested inside any `project.el' software repository, using standard relative
;; Markdown links (`[Title](relative/path.md)') and optional Eglot/Marksman LSP.
;;
;; Core commands:
;;   `my-notes-find'         - Quick switcher (open by H1/path, preview, create-on-miss)
;;   `my-notes-find-heading' - Jump to any heading across project Markdown notes
;;   `my-notes-insert-link'  - Insert `[Title](relative/path.md)', wrapping active region
;;   `my-notes-ripgrep'      - Full-text search across project Markdown files
;;   `my-notes-backlinks'    - Show verified backlinks to the current note via `xref'
;;
;; Also registers `my-notes--follow-link' on `markdown-follow-link-functions'
;; for follow-or-create, `#heading' anchor jumps, and `xref-go-back' history.

;;; Code:

(require 'cl-lib)
(require 'markdown-mode)
(require 'project)
(require 'subr-x)
(require 'url-util)
(require 'xref)

(declare-function consult--file-preview "consult" ())
(declare-function consult--lookup-cdr "consult" (selected candidates &rest args))
(declare-function consult--read "consult" (candidates &rest options))
(declare-function consult-ripgrep "consult" (&optional dir initial))
(declare-function consult-xref--preview "consult-xref" (display))

(defvar consult-ripgrep-args)

;;;; Customization

(defgroup my-notes nil
  "Per-project Markdown notes workflow."
  :group 'markdown
  :prefix "my-notes-")

(defcustom my-notes-default-directory "docs"
  "Default subdirectory relative to project root for newly created notes.
Can be overridden per project via `.dir-locals.el'."
  :type 'string
  :safe #'stringp)

(defcustom my-notes-fallback-directories '("notes")
  "Existing project subdirectories to prefer if `my-notes-default-directory'
does not yet exist (unless `my-notes-default-directory' is set buffer-locally)."
  :type '(repeat string))

(defcustom my-notes-create-missing-on-link t
  "When non-nil, `my-notes-insert-link' creates a stub file on disk for new notes."
  :type 'boolean)

(defvar my-notes--history nil
  "Minibuffer history for `my-notes' pickers.")

(defvar my-notes--heading-history nil
  "Minibuffer history for `my-notes-find-heading'.")

;;;; Helpers

(defun my-notes--project-root ()
  "Return the normalized root directory of the current `project.el' project."
  (file-name-as-directory
   (expand-file-name (project-root (project-current t)))))

(defun my-notes--slugify (text)
  "Convert TEXT into a lowercase hyphen-separated filename slug."
  (let* ((lower (downcase (string-trim text)))
         (slug (replace-regexp-in-string "[^[:alnum:]]+" "-" lower))
         (trimmed (replace-regexp-in-string "\\`-\\|-\\'" "" slug)))
    (if (string-empty-p trimmed)
        (format-time-string "note-%Y%m%d-%H%M%S")
      trimmed)))

(defun my-notes--slugify-heading (text)
  "Convert Markdown heading TEXT into a heading slug."
  (let* ((lower (downcase (my-notes--clean-heading text)))
         (stripped (replace-regexp-in-string "[^[:alnum:] _-]" "" lower)))
    (replace-regexp-in-string " " "-" stripped)))

(defun my-notes--humanize-stem (file)
  "Derive a readable title from FILE's basename stem."
  (let ((stem (file-name-base file)))
    (capitalize (replace-regexp-in-string "[-_]+" " " stem))))

(defun my-notes--check-path (root file)
  "Refuse to create FILE outside ROOT, including through symlinks."
  (unless (and (equal (file-remote-p file) (file-remote-p root))
               (file-in-directory-p (file-truename file) root))
    (user-error "Note path is outside the project: %s" file))
  file)

(defun my-notes--new-note-dir (root)
  "Return the target subdirectory (relative to ROOT) for a new note."
  (cond
   ((local-variable-p 'my-notes-default-directory)
    my-notes-default-directory)
   ((file-directory-p (expand-file-name my-notes-default-directory root))
    my-notes-default-directory)
   ((cl-find-if (lambda (dir)
                  (file-directory-p (expand-file-name dir root)))
                my-notes-fallback-directories))
   (t my-notes-default-directory)))

(defun my-notes--resolve-new-path (root input)
  "Resolve user INPUT in project ROOT to a cons (ABS-PATH . TITLE)."
  (let ((trimmed (string-trim input)))
    (when (string-empty-p trimmed)
      (user-error "Empty note name"))
    (if (string-search "/" trimmed)
        (let* ((rel (replace-regexp-in-string "\\`\\(?:\\./\\|/\\)+" "" trimmed))
               (rel (if (string-match-p "\\.md\\'" rel) rel (concat rel ".md")))
               (abs (expand-file-name rel root)))
          (cons (my-notes--check-path root abs) (my-notes--humanize-stem abs)))
      (let* ((has-ext (string-match-p "\\.md\\'" trimmed))
             (filename (if has-ext trimmed (concat (my-notes--slugify trimmed) ".md")))
             (title (if has-ext (my-notes--humanize-stem trimmed) trimmed))
             (dir (expand-file-name (my-notes--new-note-dir root) root)))
        (cons (my-notes--check-path root (expand-file-name filename dir)) title)))))

;; A positive --glob overrides ignore rules.  A file type alone can
;; include dotfiles, so explicitly exclude hidden basenames too.
(defconst my-notes--rg-options
  '("--no-require-git" "--type-add" "notesmd:*.md" "--type" "notesmd" "--glob" "!.*"))

(defun my-notes--rg (root &rest args)
  "Run ripgrep with ARGS in ROOT and return its NUL-separated records."
  (let ((default-directory root))
    (with-temp-buffer
      (let ((status (apply #'process-file "rg" nil t nil "--null" "--color" "never"
                           (append my-notes--rg-options args '(".")))))
        (pcase status
          (0 (split-string (buffer-string) "\0" t))
          (1 nil)
          (_ (user-error "Markdown search failed: %s" (string-trim (buffer-string)))))))))

(defun my-notes--project-md-files (root &optional links-only)
  "List Markdown paths relative to ROOT.
With LINKS-ONLY, prefilter for inline links and reference definitions.
Do not assume the target's basename appears literally in an encoded URL."
  (let ((default-directory root))
    (sort
     (if (executable-find "rg" t)
         (mapcar (lambda (p) (string-remove-prefix "./" p))
                 (if links-only
                     (my-notes--rg root "-l" "-i" "-e"
                                   "\\][(:](?:.*(?:\\.md|%[0-9a-f]{2})|\\s*$)")
                   (my-notes--rg root "--files")))
       (cl-loop for f in (project-files (project-current nil root))
                for rel = (file-relative-name f root)
                when (and (string-suffix-p ".md" rel)
                          (not (string-match-p "\\(?:\\`\\|/\\)\\." rel)))
                collect rel))
     #'string<)))

(defun my-notes--clean-heading (text)
  "Strip trailing ATX closing hashes and whitespace from heading TEXT."
  (string-trim (replace-regexp-in-string "[ \t]+#+[ \t]*\\'" "" text)))

(defun my-notes--prepare-markdown ()
  "Parse a temporary Markdown buffer without running editing hooks."
  (delay-mode-hooks (gfm-mode))
  (syntax-propertize (point-max))
  (goto-char (point-min)))

(defun my-notes--insert-file-or-buffer (file)
  "Insert contents of FILE, preferring a live visiting buffer if present."
  (if-let* ((buf (find-buffer-visiting file)))
      (insert (with-current-buffer buf
                (save-restriction
                  (widen)
                  (buffer-substring-no-properties (point-min) (point-max)))))
    (insert-file-contents file)))

(defun my-notes--file-headings (file)
  "Return ATX headings in FILE as a list of `(LINE LEVEL TEXT)'.
Skips headings inside fenced code blocks and HTML comments, and reads
from a live visiting buffer when FILE is already open."
  (with-temp-buffer
    (my-notes--insert-file-or-buffer file)
    (goto-char (point-min))
    (let (headings parsed)
      (while (re-search-forward "^ \\{0,3\\}\\(#\\{1,6\\}\\)[ \t]+\\(.+\\)$" nil t)
        (let ((pos (match-beginning 0))
              (level (- (match-end 1) (match-beginning 1)))
              (text (my-notes--clean-heading (match-string-no-properties 2))))
          (when (and (not parsed)
                     (save-excursion
                       (goto-char (point-min))
                       (re-search-forward "<!--\\|~~~\\|```" pos t)))
            (save-excursion (my-notes--prepare-markdown))
            (setq parsed t))
          (unless (or (string-empty-p text)
                      (and parsed (or (markdown-in-comment-p pos)
                                      (markdown-code-block-at-point-p pos))))
            (push (list (line-number-at-pos pos t) level text) headings))))
      (nreverse headings))))

(defun my-notes--heading-title (file)
  "Return the first nonempty ATX H1 in FILE, ignoring code and comments."
  (with-temp-buffer
    (insert-file-contents file)
    ;; Most files start with a plain title.  Only parse Markdown syntax
    ;; when a comment or fenced block could precede the title.
    (let (title parsed)
      (while (and (not title) (re-search-forward "^ \\{0,3\\}#[ \t]+\\(.+\\)$" nil t))
        (let ((pos (match-beginning 0))
              (text (my-notes--clean-heading (match-string-no-properties 1))))
          (when (and (not parsed)
                     (save-excursion
                       (goto-char (point-min))
                       (re-search-forward "<!--\\|~~~\\|```" pos t)))
            (save-excursion (my-notes--prepare-markdown))
            (setq parsed t))
          (unless (or (string-empty-p text)
                      (and parsed (or (markdown-in-comment-p pos)
                                      (markdown-code-block-at-point-p pos))))
            (setq title text))))
      title)))

(defun my-notes--preview (files)
  "Preview only known project FILES, never arbitrary minibuffer input."
  (let ((preview (consult--file-preview)))
    (lambda (action cand)
      (funcall preview action
               (and (gethash cand files) cand)))))

(defun my-notes--read-note (root prompt)
  "Prompt for a Markdown note in project ROOT with PROMPT.
Returns `(existing . ABS-PATH)' for an existing note or `(new . INPUT)'
when a non-matching name is entered."
  (require 'consult)
  (let* ((rel-files (my-notes--project-md-files root))
         (candidates
          (mapcar (lambda (rel)
                    (let* ((abs (expand-file-name rel root))
                           (title (my-notes--heading-title abs))
                           (label (if title
                                      (concat title "  "
                                              (propertize rel 'face 'shadow))
                                    rel)))
                      (cons label abs)))
                  rel-files))
         (abs-set (let ((ht (make-hash-table :test #'equal)))
                    (dolist (c candidates ht)
                      (puthash (cdr c) t ht))))
         (result
          (consult--read
           candidates
           :prompt prompt
           :require-match nil
           :sort nil
           :category 'my-note
           :history 'my-notes--history
           :lookup (lambda (selected cands &rest _)
                     (or (cdr (assoc selected cands))
                         (and (member selected rel-files)
                              (expand-file-name selected root))
                         selected))
           :state (my-notes--preview abs-set))))
    (if (gethash result abs-set)
        (cons 'existing result)
      (cons 'new result))))

(defun my-notes--open-note (file &optional title)
  "Open FILE, creating parent directories and an H1 TITLE only for new notes."
  (let ((new (not (file-exists-p file))))
    (when new (make-directory (file-name-directory file) t))
    (find-file file)
    (when (and new title (zerop (buffer-size)))
      (insert (format "# %s\n\n" title)))))

(defun my-notes--create-stub (file title)
  "Create FILE on disk with an H1 TITLE stub if it does not already exist."
  (unless (file-exists-p file)
    (make-directory (file-name-directory file) t)
    (with-temp-buffer
      (insert (format "# %s\n\n" title))
      (write-region (point-min) (point-max) file nil 'silent nil 'excl))))

(defun my-notes--goto-anchor (anchor)
  "Jump to ANCHOR in this buffer, numbering repeated heading slugs."
  (let ((target (downcase anchor))
        (used (make-hash-table :test #'equal))
        found)
    (save-excursion
      (goto-char (point-min))
      (syntax-propertize (point-max))
      (while (and (not found)
                  (re-search-forward "^ \\{0,3\\}#\\{1,6\\}[ \t]+\\(.+\\)$" nil t))
        (let ((pos (match-beginning 0))
              (text (match-string-no-properties 1)))
          (unless (or (markdown-code-block-at-point-p pos) (markdown-in-comment-p pos))
            (let* ((base (my-notes--slugify-heading text))
                   (slug base)
                   (n 0))
              (while (gethash slug used)
                (setq slug (format "%s-%d" base (cl-incf n))))
              (puthash slug t used)
              (when (equal slug target) (setq found pos)))))))
    (if found
        (progn (goto-char found)
               (when (eq (window-buffer) (current-buffer)) (recenter))
               t)
      (message "Heading not found: #%s" anchor)
      nil)))

;;;; Link destinations

(defconst my-notes--external-url-regexp "\\`\\(?:[[:alpha:]][[:alnum:]+.-]*:\\|//\\)")

(defun my-notes--decode (text)
  "Decode percent-encoded UTF-8 in TEXT exactly once."
  (decode-coding-string (url-unhex-string (encode-coding-string text 'utf-8)) 'utf-8))

(defun my-notes--resolve-link (root source url)
  "Return (FILE . ANCHOR) for a local Markdown URL in SOURCE under ROOT.
Split before decoding so an encoded # or ? remains part of the filename."
  ;; Markdown Mode strips angle brackets on inline links only.
  (when (and (stringp url) (string-prefix-p "<" url) (string-suffix-p ">" url))
    (setq url (substring url 1 -1)))
  (when (and (stringp url)
             (not (string-empty-p url))
             (not (string-match-p my-notes--external-url-regexp url)))
    (let* ((hash (string-search "#" url))
           (anchor (and hash (< (1+ hash) (length url))
                        (my-notes--decode (substring url (1+ hash)))))
           (path (my-notes--decode (substring url 0 (string-match "[?#]" url)))))
      (cond
       ((and anchor (string-empty-p path)) (cons source anchor))
       ((and (string-suffix-p ".md" path t)
             (not (string-match-p "[\0\n\r]" path)))
        (let ((file (if (string-prefix-p "/" path)
                        (expand-file-name (concat "." path) root)
                      (expand-file-name (concat "./" path) (file-name-directory source)))))
          (cons file anchor)))))))

(defun my-notes--link-at-point (url)
  "Return (URL . LABEL) for the Markdown link at point."
  (let* ((info (markdown-link-at-pos (point)))
         (end (nth 1 info)))
    (save-excursion
      ;; At the boundary between adjacent links Markdown Mode can
      ;; return the preceding link.  Re-read inside the destination.
      (when (and end (<= end (point)))
        (goto-char end)
        (when (looking-at markdown-regex-link-inline)
          (setq info (markdown-link-at-pos (match-beginning 5))
                url (nth 3 info))))
      ;; With both a title and spaces in <path>, Markdown Mode can
      ;; return just the first word.  Recover the full destination.
      (when (and (car info) (stringp url) (string-prefix-p "<" url)
                 (not (string-suffix-p ">" url)))
        (goto-char (car info))
        (when (looking-at markdown-regex-link-inline)
          (setq url (match-string-no-properties 6)))))
    (cons url (string-trim (or (nth 2 info) "")))))

(defun my-notes--follow-link (url)
  "Follow local Markdown URL in a project, creating missing notes on demand."
  (when-let* ((source buffer-file-name)
              (project (project-current nil (file-name-directory source)))
              (root (project-root project))
              (link (my-notes--link-at-point url))
              (dest (my-notes--resolve-link root source (car link))))
    (let ((file (car dest))
          (anchor (cdr dest))
          (origin (point-marker)))
      (unless (equal file source)
        (if (file-exists-p file)
            (find-file file)
          (my-notes--check-path root file)
          (my-notes--open-note file (if (string-empty-p (cdr link))
                                        (my-notes--humanize-stem file)
                                      (cdr link)))))
      (when anchor (my-notes--goto-anchor anchor))
      (unless (and (eq (marker-buffer origin) (current-buffer))
                   (= (marker-position origin) (point)))
        (xref-push-marker-stack origin))
      t)))

;;;; Interactive Commands

;;;###autoload
(defun my-notes-find ()
  "Open an existing Markdown note in the current project, or create a new one."
  (interactive)
  (let* ((root (my-notes--project-root))
         (choice (my-notes--read-note root "Project note: ")))
    (pcase choice
      (`(existing . ,file)
       (find-file file))
      (`(new . ,input)
       (pcase-let ((`(,file . ,title) (my-notes--resolve-new-path root input)))
         (my-notes--open-note file title))))))

(defun my-notes--collect-headings (root)
  "Return `(LABEL . XREF-ITEM)' candidates for all Markdown headings in ROOT.
Each LABEL embeds the heading, note H1 title (when distinct), relative
path, and line number so `orderless' can filter by note name or heading."
  (cl-loop for rel in (my-notes--project-md-files root)
           for abs = (expand-file-name rel root)
           for headings = (my-notes--file-headings abs)
           for first-h1 = (cl-find 1 headings :key #'cadr)
           for note-title = (nth 2 first-h1)
           for first-h1-line = (car first-h1)
           append
           (mapcar
            (lambda (heading)
              (pcase-let* ((`(,line ,level ,text) heading)
                           (hashes (propertize (make-string level ?#) 'face 'shadow))
                           (context (if (and note-title (not (= line first-h1-line)))
                                        (format "%s  %s:%d" note-title rel line)
                                      (format "%s:%d" rel line)))
                           (label (concat hashes " " text "  "
                                          (propertize context 'face 'shadow)))
                           (item (xref-make text (xref-make-file-location abs line 0))))
                (cons label item)))
            headings)))

(defun my-notes--read-heading (choices)
  "Select a heading `xref-item' from CHOICES with live preview."
  (require 'consult)
  (require 'consult-xref)
  (consult--read choices
                 :prompt "Project heading: "
                 :require-match t
                 :sort nil
                 :category 'my-note-heading
                 :history 'my-notes--heading-history
                 :lookup #'consult--lookup-cdr
                 :state (consult-xref--preview #'switch-to-buffer)))

;;;###autoload
(defun my-notes-find-heading ()
  "Search and jump to a Markdown heading across the current project."
  (interactive)
  (let* ((root (my-notes--project-root))
         (choices (my-notes--collect-headings root)))
    (if (null choices)
        (message "No Markdown headings in %s" (abbreviate-file-name root))
      (let ((origin (point-marker))
            (item (my-notes--read-heading choices)))
        (xref-pop-to-location item)
        (unless (and (eq (marker-buffer origin) (current-buffer))
                     (= (marker-position origin) (point)))
          (xref-push-marker-stack origin))))))

;;;###autoload
(defun my-notes-insert-link ()
  "Insert a relative Markdown link to a project note, wrapping active region."
  (interactive)
  (unless buffer-file-name
    (user-error "Save buffer to a file before inserting a relative link"))
  (let* ((root (my-notes--project-root))
         (region-active (use-region-p))
         (beg (and region-active (region-beginning)))
         (end (and region-active (region-end)))
         (region-text (and region-active (buffer-substring-no-properties beg end)))
         (choice (my-notes--read-note root "Link to note: "))
         target title)
    (pcase choice
      (`(existing . ,file)
       (setq target file
             title (or region-text (my-notes--heading-title file) (my-notes--humanize-stem file))))
      (`(new . ,input)
       (pcase-let ((`(,file . ,new-title) (my-notes--resolve-new-path root input)))
         (setq target file
               title (or region-text new-title))
         (when my-notes-create-missing-on-link
           (my-notes--create-stub file new-title)))))
    (let* ((rel (file-relative-name target (file-name-directory buffer-file-name)))
           (encoded (mapconcat #'url-hexify-string (split-string rel "/") "/"))
           (label (replace-regexp-in-string "[][\\\\]" (lambda (s) (concat "\\" s))
                                            title t t)))
      (atomic-change-group
        (when region-active
          (delete-region beg end)
          (goto-char beg))
        (insert (format "[%s](%s)" label encoded))))))

;;;###autoload
(defun my-notes-ripgrep ()
  "Search across all Markdown notes in the current project with `consult-ripgrep'."
  (interactive)
  (require 'consult)
  (let* ((root (my-notes--project-root))
         (consult-ripgrep-args
          (append (ensure-list consult-ripgrep-args) my-notes--rg-options)))
    (consult-ripgrep root)))

(defun my-notes--backlinks-in-file (root source target)
  "Find links in saved SOURCE whose destinations resolve to TARGET in ROOT."
  (with-temp-buffer
    (insert-file-contents source)
    (my-notes--prepare-markdown)
    (let ((pattern (concat markdown-regex-link-inline "\\|"
                           markdown-regex-reference-definition))
          hits)
      ;; A reference definition is one link, regardless of how many
      ;; times its label is used.  Keep the position of each occurrence.
      (while (re-search-forward pattern nil t)
        (let* ((ref (equal (match-string 4) ":"))
               (start (match-beginning (if ref 1 2)))
               (url (cond
                     (ref (match-string-no-properties 5))
                     ((match-beginning 1) nil) ; image
                     ((string-search "(" (match-string 6))
                      ;; The regex stops at the first closing paren.
                      ;; Ask Markdown Mode to balance nested parentheses.
                      (nth 3 (markdown-link-at-pos (1+ start))))
                     (t (string-trim (match-string-no-properties 6))))))
          (when-let* ((dest (my-notes--resolve-link root source url))
                      ((file-equal-p (car dest) target))
                      ((not (or (markdown-code-block-at-point-p start)
                                (markdown-in-comment-p start)
                                (markdown-inline-code-at-point-p start)))))
            (save-excursion
              (goto-char start)
              (push (xref-make
                     (string-trim (buffer-substring-no-properties (pos-bol) (pos-eol)))
                     (xref-make-file-location source (line-number-at-pos)
                                              (- start (pos-bol))))
                    hits)))))
      (nreverse hits))))

(defun my-notes--collect-backlinks (root target-file)
  "Return xref items for saved Markdown links in ROOT to TARGET-FILE."
  (cl-loop for rel in (my-notes--project-md-files root t)
           for source = (expand-file-name rel root)
           unless (file-equal-p source target-file)
           append (my-notes--backlinks-in-file root source target-file)))

(defun my-notes--read-backlink (root xrefs)
  "Select from XREFS in ROOT with a preview, even for a single hit."
  (require 'consult-xref)
  (let ((choices
         (mapcar (lambda (item)
                   (let ((loc (xref-item-location item)))
                     (cons (format "%s:%d:%d  %s"
                                   (file-relative-name (xref-file-location-file loc) root)
                                   (xref-file-location-line loc)
                                   (1+ (xref-file-location-column loc))
                                   (xref-item-summary item))
                           item)))
                 xrefs)))
    (consult--read choices :prompt "Backlink: " :require-match t :sort nil
                   :category 'my-note-backlink
                   :lookup #'consult--lookup-cdr
                   :state (consult-xref--preview #'switch-to-buffer))))

;;;###autoload
(defun my-notes-backlinks ()
  "Show all project Markdown links to the current note."
  (interactive)
  (unless buffer-file-name
    (user-error "Buffer is not visiting a file"))
  (let* ((root (my-notes--project-root))
         (xrefs (my-notes--collect-backlinks root buffer-file-name)))
    (if (null xrefs)
        (message "No backlinks to %s" (file-relative-name buffer-file-name root))
      (let ((origin (point-marker))
            (item (my-notes--read-backlink root xrefs)))
        (xref-pop-to-location item)
        (xref-push-marker-stack origin)))))

;;;###autoload
(defun my-notes-setup ()
  "Register `my-notes' hooks in `markdown-mode' buffers."
  (add-hook 'markdown-follow-link-functions #'my-notes--follow-link nil t))

(provide 'my-notes)
;;; my-notes.el ends here
