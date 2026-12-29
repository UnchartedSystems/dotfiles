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
;;   `my-notes-insert-heading-link' - Link to a specific project heading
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

(defcustom my-notes-heading-link-separator " # "
  "Separator between the note title and heading in generated link labels."
  :type 'string)

(defvar my-notes--history nil
  "Minibuffer history for `my-notes' pickers.")

(defvar my-notes--heading-history nil
  "Minibuffer history for project heading pickers.")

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

;; TODO Revisit heading links after testing them in real notes.
;; - Check rename edits against the exact target before applying them.
;;   Marksman can conflate Foo_bar and Foobar.  Renaming or reordering
;;   duplicate headings can also shift suffixes and silently retarget links.
;; - Offer to refresh generated labels on rename.  Marksman updates the
;;   fragment but leaves the label unchanged.  Preserve hand-written prose.
;; - Check same-file and cross-file fragments for missing or ambiguous
;;   headings.  Marksman can miss stale inline anchors.  Backlinks only
;;   check which file a saved link points to and skip same-file links.
;; - Test headings containing emphasis or links against GitHub's anchors.
;;   This slugger works from Markdown source and can include inline markup
;;   or link destinations.  Keep existing anchors usable if the rules change.
;; - Consider showing parent context when duplicate headings produce
;;   identical labels with URLs hidden.
;; - Flag projects where Marksman lacks cross-file support.  A .project
;;   marker alone works for project.el but Marksman may need .marksman.toml.

(defun my-notes--slugify-heading (text)
  "Convert cleaned Markdown heading TEXT into a heading slug."
  (let* ((lower (downcase text))
         (stripped (replace-regexp-in-string "[^[:alnum:] _-]" "" lower)))
    (replace-regexp-in-string " " "-" stripped)))

(defun my-notes--next-slug (text used)
  "Allocate a unique slug for TEXT in this document's USED table.
Leave unaddressable headings empty, even when repeated."
  (let* ((base (my-notes--slugify-heading text))
         (slug base)
         (n (gethash base used 0)))
    (unless (string-empty-p base)
      ;; Remember the last suffix, but also reserve each individual slug
      ;; since it can occur literally as a later heading (e.g. Rules-1).
      (while (gethash slug used)
        (setq slug (format "%s-%d" base (cl-incf n))))
      (puthash slug 0 used)
      (puthash base n used))
    slug))

(defun my-notes--normalize-slug (slug)
  "Approximate Marksman's spelling of SLUG for fallback lookup."
  (let* ((plain (replace-regexp-in-string "_" "" slug))
         (collapsed (replace-regexp-in-string "-+" "-" plain)))
    (string-trim collapsed "-" "-")))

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
  (let ((default-directory root)
        (env process-environment)
        (ep exec-path))
    (with-temp-buffer
      (let* ((process-environment env)
             (exec-path ep)
             (status (apply #'process-file "rg" nil t nil "--null" "--color" "never"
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

(cl-defstruct my-notes--heading
  file pos line level text slug note-title)

(defun my-notes--file-headings (source &optional title-only)
  "Scan ATX headings in SOURCE, a file name or buffer, in document order.
Prefer live edits, including text outside any narrowing.  Parse a copy so
that heading discovery and link following use identical Markdown syntax.
With TITLE-ONLY, stop at the first H1 and skip slug allocation."
  (let* ((buf (if (bufferp source) source (find-buffer-visiting source)))
         (file (if (bufferp source) (buffer-file-name source) source))
         (used (unless title-only (make-hash-table :test #'equal)))
         (pattern (if title-only "^ \\{0,3\\}\\(#\\)[ \t]+\\(.+\\)$"
                    "^ \\{0,3\\}\\(#\\{1,6\\}\\)[ \t]+\\(.+\\)$"))
         (previous 1)
         (line 1)
         headings title parsed)
    (with-temp-buffer
      (if buf
          (insert (with-current-buffer buf
                    (save-restriction
                      (widen)
                      (buffer-substring-no-properties (point-min) (point-max)))))
        (insert-file-contents file))
      (goto-char (point-min))
      ;; Skip leading YAML frontmatter so `# comments' inside it are not headings.
      (when (looking-at "\\`---[ \t]*\r?\n\\(?:.*\n\\)*?\\(?:---\\|\\.\\.\\.\\)[ \t]*\\(?:\r?\n\\|\\'\\)")
        (let ((fm-end (match-end 0)))
          (cl-incf line (count-lines previous fm-end))
          (setq previous fm-end)
          (goto-char fm-end)))
      (while (and (not (and title-only title)) (re-search-forward pattern nil t))
        (let ((pos (match-beginning 0))
              (level (- (match-end 1) (match-beginning 1)))
              (text (my-notes--clean-heading (match-string-no-properties 2))))
          ;; Only check the text since the last heading for fences/comments.
          (when (and (not parsed)
                     (save-excursion
                       (goto-char previous)
                       (re-search-forward "<!--\\|~~~\\|```" pos t)))
            (save-excursion (my-notes--prepare-markdown))
            (setq parsed t))
          (cl-incf line (count-lines previous pos))
          (setq previous pos)
          (unless (or (string-empty-p text)
                      (and parsed (or (markdown-in-comment-p pos)
                                      (markdown-code-block-at-point-p pos))))
            (when (and (= level 1) (not title))
              (setq title text))
            (push (make-my-notes--heading
                   :file file :pos pos :line line
                   :level level :text text :slug (and used (my-notes--next-slug text used)))
                  headings)))))
    (dolist (heading headings)
      (setf (my-notes--heading-note-title heading) title))
    (nreverse headings)))

(defun my-notes--heading-title (file)
  "Return the first nonempty ATX H1 in FILE, ignoring code and comments."
  (when-let* ((heading (car (my-notes--file-headings file t))))
    (my-notes--heading-text heading)))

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
  "Jump to ANCHOR using document-wide numbering, even when narrowed.
Prefer exact slugs.  Only follow a normalized alias if it is unique."
  (let* ((target (downcase anchor))
         (headings (my-notes--file-headings (current-buffer)))
         (exact (and (not (string-empty-p target))
                     (cl-find target headings :key #'my-notes--heading-slug :test #'equal)))
         (aliases
          (unless exact
            (let ((key (my-notes--normalize-slug target)))
              (unless (string-empty-p key)
                (cl-loop for heading in headings
                         when (equal key (my-notes--normalize-slug
                                          (my-notes--heading-slug heading)))
                         collect heading))))))
    (cond
     ((cdr aliases) (message "Ambiguous heading: #%s" anchor) nil)
     ((or exact aliases)
      (let ((pos (my-notes--heading-pos (or exact (car aliases)))))
        (unless (and (<= (point-min) pos) (< pos (point-max))) (widen))
        (goto-char pos)
        (when (eq (window-buffer) (current-buffer)) (recenter))
        t))
     (t (message "Heading not found: #%s" anchor) nil))))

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
      (unless (or (equal (expand-file-name file) (expand-file-name source))
                  (file-equal-p file source))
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
  "Return `(LABEL . HEADING)' candidates for Markdown headings in ROOT.
Include the note title, path and line in LABEL for Orderless filtering."
  (cl-loop for rel in (my-notes--project-md-files root)
           for headings = (my-notes--file-headings (expand-file-name rel root))
           for first-h1 = (cl-find 1 headings :key #'my-notes--heading-level)
           append
           (cl-loop for heading in headings
                    for level = (my-notes--heading-level heading)
                    for title = (my-notes--heading-note-title heading)
                    for line = (my-notes--heading-line heading)
                    for context = (if (and title (not (eq heading first-h1)))
                                      (format "%s  %s:%d" title rel line)
                                    (format "%s:%d" rel line))
                    for label = (concat (propertize (make-string level ?#) 'face 'shadow)
                                        " " (my-notes--heading-text heading) "  "
                                        (propertize context 'face 'shadow))
                    collect (cons label heading))))

(defun my-notes--heading-xref (heading)
  "Build an xref item for HEADING when previewing or jumping."
  (xref-make (my-notes--heading-text heading)
             (xref-make-file-location (my-notes--heading-file heading)
                                      (my-notes--heading-line heading) 0)))

(defun my-notes--read-heading (root &optional prompt)
  "Select a heading in ROOT with live preview and optional PROMPT."
  (require 'consult)
  (require 'consult-xref)
  (let ((choices (my-notes--collect-headings root)))
    (if (null choices)
        (progn (message "No Markdown headings in %s" (abbreviate-file-name root)) nil)
      (let ((preview (consult-xref--preview #'switch-to-buffer)))
        (consult--read choices
                       :prompt (or prompt "Project heading: ")
                       :require-match t
                       :sort nil
                       :category 'my-note-heading
                       :history 'my-notes--heading-history
                       :lookup #'consult--lookup-cdr
                       :state (lambda (action heading)
                                (funcall preview action
                                         (and heading (my-notes--heading-xref heading)))))))))

;;;###autoload
(defun my-notes-find-heading ()
  "Search and jump to a Markdown heading across the current project."
  (interactive)
  (let ((origin (point-marker)))
    (when-let* ((heading (my-notes--read-heading (my-notes--project-root))))
      (xref-pop-to-location (my-notes--heading-xref heading))
      (unless (and (eq (marker-buffer origin) (current-buffer))
                   (= (marker-position origin) (point)))
        (xref-push-marker-stack origin)))))

(defun my-notes--encode-link-target (source target &optional anchor)
  "Encode the relative path from SOURCE to TARGET and append ANCHOR.
Use only the fragment for a heading in the same file."
  (if (and anchor
           (or (equal (expand-file-name source) (expand-file-name target))
               (file-equal-p source target)))
      (concat "#" anchor)
    (let ((rel (file-relative-name target (file-name-directory source))))
      (concat (mapconcat #'url-hexify-string (split-string rel "/") "/")
              (when anchor (concat "#" anchor))))))

(defun my-notes--read-note-link (root source)
  "Read or create a note in ROOT and return (LABEL . DESTINATION) for SOURCE."
  (pcase (my-notes--read-note root "Link to note: ")
    (`(existing . ,file)
     (cons (or (my-notes--heading-title file) (my-notes--humanize-stem file))
           (my-notes--encode-link-target source file)))
    (`(new . ,input)
     (pcase-let ((`(,file . ,title) (my-notes--resolve-new-path root input)))
       (when my-notes-create-missing-on-link
         (my-notes--create-stub file title))
       (cons title (my-notes--encode-link-target source file))))))

(defun my-notes--read-heading-link (root source)
  "Select a heading in ROOT and return (LABEL . DESTINATION) for SOURCE."
  (when-let* ((heading (my-notes--read-heading root "Link to heading: ")))
    (let* ((file (my-notes--heading-file heading))
           (text (my-notes--heading-text heading))
           (slug (my-notes--heading-slug heading))
           (title (or (my-notes--heading-note-title heading)
                      (my-notes--humanize-stem file))))
      (when (string-empty-p slug)
        (user-error "Heading has no usable anchor: %s" text))
      (let ((dest (my-notes--encode-link-target source file slug)))
        (cons (if (or (string-prefix-p "#" dest) (equal title text))
                  text
                (concat title my-notes-heading-link-separator text))
              dest)))))

(defun my-notes--insert-link (reader)
  "Insert the link returned by READER, using the active region as its label."
  (unless buffer-file-name
    (user-error "Save buffer to a file before inserting a relative link"))
  (barf-if-buffer-read-only)
  (let* ((beg (and (use-region-p) (region-beginning)))
         (end (and beg (region-end)))
         (region-text (and beg (buffer-substring-no-properties beg end)))
         (link (funcall reader (my-notes--project-root) buffer-file-name)))
    (when link
      (let ((label (replace-regexp-in-string
                    "[][\\\\]" (lambda (s) (concat "\\" s)) (or region-text (car link)) t t)))
        (atomic-change-group
          (when beg
            (delete-region beg end)
            (goto-char beg))
          (insert (format "[%s](%s)" label (cdr link))))))))

;;;###autoload
(defun my-notes-insert-heading-link ()
  "Link to a project heading, wrapping the active region when present.
Always include the heading anchor, even for the note's primary title."
  (interactive)
  (my-notes--insert-link #'my-notes--read-heading-link))

;;;###autoload
(defun my-notes-insert-link (&optional heading)
  "Link to a project note, wrapping the active region when present.
With prefix argument HEADING, call `my-notes-insert-heading-link'."
  (interactive "P")
  (if heading
      (my-notes-insert-heading-link)
    (my-notes--insert-link #'my-notes--read-note-link)))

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
    (let ((pattern (concat markdown-regex-link-inline "\\|"
                           markdown-regex-reference-definition))
          parsed hits)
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
                      (unless parsed
                        (save-excursion
                          (save-match-data (my-notes--prepare-markdown)))
                        (setq parsed t))
                      (nth 3 (markdown-link-at-pos (1+ start))))
                     (t (string-trim (match-string-no-properties 6))))))
          (when-let* ((dest (my-notes--resolve-link root source url))
                      ((file-equal-p (car dest) target)))
            (unless parsed
              (save-excursion
                (save-match-data (my-notes--prepare-markdown)))
              (setq parsed t))
            (unless (or (markdown-code-block-at-point-p start)
                        (markdown-in-comment-p start)
                        (markdown-inline-code-at-point-p start))
              (save-excursion
                (goto-char start)
                (push (xref-make
                       (string-trim (buffer-substring-no-properties (pos-bol) (pos-eol)))
                       (xref-make-file-location source (line-number-at-pos)
                                                (- start (pos-bol))))
                      hits))))))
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
