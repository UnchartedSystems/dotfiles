;;; my-home.el --- Magit-section Mission Control home buffer  -*- lexical-binding: t; -*-

;;; Commentary:
;; A lightweight, keyboard-driven home buffer built on `magit-section' that
;; replaces `emacs-dashboard'.  Shows all `project.el' projects with async
;; Jujutsu/Git status and live session badges, active Ghostel/CIDER/agent-shell
;; buffers, recent files, bookmarks, and quick actions.

;;; Code:

(require 'bookmark)
(require 'cl-lib)
(require 'eieio)
(require 'magit-section)
(require 'project)
(require 'recentf)
(require 'subr-x)

(declare-function agent-shell "agent-shell" (&optional arg))
(declare-function avy-process "avy" (candidates &optional overlay-fn cleanup-fn))
(declare-function cider-jack-in "cider" (params))
(declare-function consult-project-buffer "consult" ())
(declare-function consult-ripgrep "consult" (&optional dir initial))
(declare-function elpaca-manager "elpaca-manager" (&optional recache))
(declare-function ghostel "ghostel" (&optional arg))
(declare-function ghostel-project "ghostel-project" (&optional arg))
(declare-function ghostel-project-new "ghostel-project" ())
(declare-function ghostel-status-buffer-state "ghostel-status" (buffer &optional states))
(declare-function magit-status-setup-buffer "magit-status" (&optional directory))
(declare-function majutsu-log "majutsu-log" (&optional directory))
(declare-function my-notes-find "my-notes" ())
(declare-function my-notes-find-heading "my-notes" ())
(declare-function my-notes-ripgrep "my-notes" ())
(declare-function project-overview "my-consult-project" ())
(declare-function nerd-icons-codicon "nerd-icons" (icon-name &rest args))
(declare-function nerd-icons-icon-for-file "nerd-icons" (file &rest arg-overrides))
(declare-function nerd-icons-octicon "nerd-icons" (icon-name &rest args))

(defvar avy-action)
(defvar avy-all-windows)
(defvar avy-command)

;;;; Customization

(defgroup my-home nil
  "Mission Control home buffer built on `magit-section'."
  :group 'convenience
  :prefix "my-home-")

(defcustom my-home-buffer-name "*home*"
  "Name of the Mission Control buffer."
  :type 'string)

(defcustom my-home-default-directory "~/"
  "Default directory for the Mission Control `*home*' buffer."
  :type 'directory)

(defcustom my-home-recents-limit 10
  "Maximum number of recent files to display."
  :type 'natnum)

(defcustom my-home-bookmarks-limit 10
  "Maximum number of bookmarks to display."
  :type 'natnum)

(defcustom my-home-vcs-async t
  "When non-nil, probe Jujutsu/Git status asynchronously for local projects."
  :type 'boolean)

(defcustom my-home-vcs-timeout 5
  "Seconds before cancelling an unresponsive VCS status probe."
  :type 'number)

(defcustom my-home-jj-ignore-working-copy nil
  "When non-nil, pass `--ignore-working-copy' to `jj' status probes.
Avoids taking a working-copy snapshot during passive refreshes, at the cost
of not reflecting unsnapshotted edits."
  :type 'boolean)

(defcustom my-home-quick-actions
  '(("Open init.el"   "nf-cod-settings_gear" my-home--open-init-file)
    ("Add project"    "nf-cod-new_folder"    my-home-add-project)
    ("Switch project" "nf-cod-folder"        project-switch-project)
    ("New Ghostel"    "nf-cod-terminal"      ghostel)
    ("Agent Shell"    "nf-cod-sparkle"       agent-shell)
    ("Elpaca manager" "nf-cod-package"       elpaca-manager)
    ("Scratch buffer" "nf-cod-edit"          scratch-buffer))
  "List of quick actions shown in the Quick Actions section.
Each element has the form (LABEL CODICON-NAME COMMAND)."
  :type '(repeat (list string string function)))

;;;; Section Classes

(defclass my-home-root-section (magit-section) ())
(defclass my-home-group-section (magit-section) ())
(defclass my-home-project-section (magit-section) ())
(defclass my-home-buffer-section (magit-section) ())
(defclass my-home-file-section (magit-section) ())
(defclass my-home-bookmark-section (magit-section) ())
(defclass my-home-action-section (magit-section) ())

;;;; Internal State

(defvar my-home--vcs-cache (make-hash-table :test #'equal)
  "Map normalized project roots to cached VCS status plists.")

(defvar my-home--vcs-generation 0
  "Monotonic counter used to discard stale async VCS probe results.")

(defvar my-home--vcs-processes (make-hash-table :test #'equal)
  "Map normalized project roots to active async VCS probe processes.")

(defvar my-home--redraw-timer nil
  "Debounce timer coalescing async VCS redraws.")

(defconst my-home--jj-template
  (concat "change_id.shortest(8) ++ \"\\t\""
          " ++ local_bookmarks.join(\",\") ++ \"\\t\""
          " ++ if(empty, \"clean\", \"dirty\") ++ \"\\t\""
          " ++ if(conflict, \"conflict\", \"\") ++ \"\\t\""
          " ++ description.first_line() ++ \"\\n\"")
  "Jujutsu template for single-call working-copy status probes.")

;;;; Helpers

(defun my-home--normalize-dir (dir)
  "Return expanded directory name for DIR with trailing slash."
  (file-name-as-directory (expand-file-name dir)))

(defun my-home--default-directory ()
  "Return the normalized `default-directory' for the Mission Control buffer."
  (abbreviate-file-name
   (file-name-as-directory
    (expand-file-name (or my-home-default-directory "~")))))

(defun my-home--project-name (root)
  "Return display name for project ROOT."
  (file-name-nondirectory (directory-file-name root)))

(defun my-home--icon (kind name &optional face)
  "Return a Nerd Icon string of KIND (`codicon', `octicon', or `file'), or \"\"."
  (when (or (featurep 'nerd-icons) (require 'nerd-icons nil t))
    (let ((icon (ignore-errors
                  (pcase kind
                    ('codicon (if face
                                  (nerd-icons-codicon name :face face)
                                (nerd-icons-codicon name)))
                    ('octicon (if face
                                  (nerd-icons-octicon name :face face)
                                (nerd-icons-octicon name)))
                    ('file    (nerd-icons-icon-for-file name))))))
      (if (stringp icon) (concat icon " ") ""))))

(defun my-home--open-init-file ()
  "Open `user-init-file'."
  (interactive)
  (find-file user-init-file))

(defun my-home--known-projects ()
  "Return normalized roots from `project-known-project-roots'.
Drops nonexistent local directories while keeping remote/TRAMP roots."
  (let (roots)
    (dolist (root (project-known-project-roots))
      (cond
       ((file-remote-p root)
        (push (file-name-as-directory root) roots))
       ((file-directory-p root)
        (push (my-home--normalize-dir root) roots))))
    (delete-dups (nreverse roots))))

;;;; Async VCS Probing

(defun my-home--parse-jj-output (output)
  "Parse `jj log' OUTPUT produced by `my-home--jj-template' into a status plist."
  (let* ((lines (split-string (string-trim-right output "[\r\n]+") "\n" t))
         (line (seq-find (lambda (l) (string-search "\t" l)) lines))
         (parts (and line (split-string line "\t"))))
    (if (and parts (>= (length parts) 4))
        (let ((change (nth 0 parts))
              (bookmarks (nth 1 parts))
              (state (nth 2 parts))
              (conflict (nth 3 parts))
              (desc (string-join (nthcdr 4 parts) "\t")))
          (list :vcs 'jj
                :state 'ok
                :change change
                :bookmarks (unless (string-empty-p bookmarks) bookmarks)
                :dirty (string= state "dirty")
                :conflict (string= conflict "conflict")
                :desc (unless (string-empty-p desc) desc)))
      (list :vcs 'jj :state 'error))))

(defun my-home--parse-git-status (output)
  "Parse `git status --porcelain=v2 --branch' OUTPUT into a status plist."
  (let ((branch nil)
        (ahead 0)
        (behind 0)
        (dirty 0))
    (dolist (line (split-string output "\n" t))
      (cond
       ((string-prefix-p "# branch.head " line)
        (setq branch (substring line (length "# branch.head "))))
       ((string-prefix-p "# branch.ab " line)
        (when (string-match "\\+\\([0-9]+\\) -\\([0-9]+\\)" line)
          (setq ahead (string-to-number (match-string 1 line))
                behind (string-to-number (match-string 2 line)))))
       ((not (string-prefix-p "#" line))
        (setq dirty (1+ dirty)))))
    (list :vcs 'git
          :state 'ok
          :branch (or branch "HEAD")
          :ahead ahead
          :behind behind
          :dirty-count dirty)))

(defun my-home--schedule-redraw ()
  "Schedule a coalesced in-place redraw of the Mission Control buffer."
  (when (timerp my-home--redraw-timer)
    (cancel-timer my-home--redraw-timer))
  (setq my-home--redraw-timer
        (run-with-timer
         0.05 nil
         (lambda ()
           (setq my-home--redraw-timer nil)
           (when-let* ((buf (get-buffer my-home-buffer-name)))
             (when (buffer-live-p buf)
               (with-current-buffer buf
                 (when (derived-mode-p 'my-home-mode)
                   (my-home--render t)))))))))

(defun my-home--cancel-vcs-process (root)
  "Cancel any in-flight VCS status probe for ROOT."
  (when-let* ((proc (gethash root my-home--vcs-processes)))
    (remhash root my-home--vcs-processes)
    (when (process-live-p proc)
      (delete-process proc))))

(defun my-home--cancel-all-vcs-processes ()
  "Cancel all in-flight VCS status probes."
  (maphash (lambda (_root proc)
             (when (process-live-p proc)
               (delete-process proc)))
           my-home--vcs-processes)
  (clrhash my-home--vcs-processes))

(defun my-home--start-vcs-process (root generation vcs command parser)
  "Run COMMAND asynchronously in ROOT for VCS and parse output with PARSER.
Results are ignored if GENERATION no longer matches `my-home--vcs-generation'."
  (my-home--cancel-vcs-process root)
  (let* ((default-directory root)
         (out-buf (generate-new-buffer " *my-home-vcs*"))
         (err-buf (generate-new-buffer " *my-home-vcs-stderr*"))
         timer proc)
    (condition-case nil
        (progn
          (setq proc
                (make-process
                 :name (format "my-home-%s" vcs)
                 :buffer out-buf
                 :stderr err-buf
                 :command command
                 :connection-type 'pipe
                 :noquery t
                 :sentinel
                 (lambda (process _event)
                   (when (memq (process-status process) '(exit signal))
                     (unwind-protect
                         (progn
                           (when (timerp timer)
                             (cancel-timer timer))
                           (when (eq (gethash root my-home--vcs-processes) process)
                             (remhash root my-home--vcs-processes))
                           (when (= generation my-home--vcs-generation)
                             (let ((info (if (and (eq (process-status process) 'exit)
                                                  (zerop (process-exit-status process))
                                                  (buffer-live-p out-buf))
                                             (funcall parser
                                                      (with-current-buffer out-buf
                                                        (buffer-string)))
                                           (list :vcs vcs :state 'error))))
                               (puthash root info my-home--vcs-cache)
                               (my-home--schedule-redraw))))
                       (when (buffer-live-p out-buf)
                         (kill-buffer out-buf))
                       (when (buffer-live-p err-buf)
                         (kill-buffer err-buf)))))))
          (puthash root proc my-home--vcs-processes)
          (when (and my-home-vcs-timeout (> my-home-vcs-timeout 0))
            (setq timer
                  (run-at-time my-home-vcs-timeout nil
                               (lambda ()
                                 (when (process-live-p proc)
                                   (delete-process proc)))))))
      (error
       (when (timerp timer)
         (cancel-timer timer))
       (when (buffer-live-p out-buf)
         (kill-buffer out-buf))
       (when (buffer-live-p err-buf)
         (kill-buffer err-buf))
       (puthash root (list :vcs vcs :state 'error) my-home--vcs-cache)))))

(defun my-home--probe-vcs (root generation)
  "Probe VCS status for project ROOT under GENERATION."
  (cond
   ((file-remote-p root)
    (puthash root '(:vcs remote :state ok) my-home--vcs-cache))
   ((not my-home-vcs-async)
    (puthash root '(:vcs none :state ok) my-home--vcs-cache))
   ((and (file-directory-p (expand-file-name ".jj" root))
         (executable-find "jj"))
    (puthash root '(:vcs jj :state loading) my-home--vcs-cache)
    (my-home--start-vcs-process
     root generation 'jj
     (append (list "jj" "--quiet" "log" "-r" "@" "--no-graph" "--color=never" "--no-pager")
             (when my-home-jj-ignore-working-copy
               (list "--ignore-working-copy"))
             (list "-T" my-home--jj-template))
     #'my-home--parse-jj-output))
   ((and (file-exists-p (expand-file-name ".git" root))
         (executable-find "git"))
    (puthash root '(:vcs git :state loading) my-home--vcs-cache)
    (my-home--start-vcs-process
     root generation 'git
     '("git" "--no-optional-locks" "status" "--porcelain=v2" "--branch")
     #'my-home--parse-git-status))
   (t
    (puthash root '(:vcs none :state ok) my-home--vcs-cache))))

(defun my-home--format-vcs (info)
  "Format cached VCS status plist INFO for a project row."
  (pcase (plist-get info :state)
    ('loading (propertize "…" 'face 'shadow))
    ('error   (propertize (format "%s ?" (or (plist-get info :vcs) "vcs")) 'face 'shadow))
    (_
     (pcase (plist-get info :vcs)
       ('jj
        (let* ((change (propertize (or (plist-get info :change) "") 'face 'font-lock-constant-face))
               (bms (plist-get info :bookmarks))
               (bm-str (when bms
                         (concat " " (propertize (format "(%s)" bms)
                                                 'face 'font-lock-function-name-face))))
               (status (cond
                        ((plist-get info :conflict)
                         (propertize "conflict" 'face 'error))
                        ((plist-get info :dirty)
                         (propertize "dirty" 'face 'warning))
                        (t
                         (propertize "clean" 'face 'success)))))
          (concat (propertize "jj " 'face 'font-lock-keyword-face)
                  change (or bm-str "") " " status)))
       ('git
        (let* ((branch (propertize (or (plist-get info :branch) "HEAD")
                                   'face 'font-lock-function-name-face))
               (ahead (or (plist-get info :ahead) 0))
               (behind (or (plist-get info :behind) 0))
               (dirty (or (plist-get info :dirty-count) 0))
               (ab (concat (when (> ahead 0) (format " ↑%d" ahead))
                           (when (> behind 0) (format " ↓%d" behind))))
               (state (if (> dirty 0)
                          (propertize (format "*%d" dirty) 'face 'warning)
                        (propertize "clean" 'face 'success))))
          (concat (propertize "git " 'face 'font-lock-keyword-face)
                  branch
                  (if (string-empty-p ab) "" (propertize ab 'face 'shadow))
                  " " state)))
       ('remote (propertize "remote" 'face 'shadow))
       (_       (propertize "local" 'face 'shadow))))))

;;;; Live Session & Buffer Discovery

(defun my-home--match-project-root (dir roots)
  "Return the most specific root in ROOTS containing DIR, or nil."
  (when (and dir (not (file-remote-p dir)))
    (let ((norm (my-home--normalize-dir dir))
          (best nil))
      (dolist (root roots)
        (when (and (not (file-remote-p root))
                   (string-prefix-p root norm)
                   (or (null best) (> (length root) (length best))))
          (setq best root)))
      best)))

(defun my-home--ghostel-state (buf)
  "Return Ghostel urgency state symbol for BUF, or nil."
  (when (fboundp 'ghostel-status-buffer-state)
    (ignore-errors
      (ghostel-status-buffer-state buf '(blocked error done working idle)))))

(defun my-home--collect-live-state (roots)
  "Scan live buffers and group sessions and project buffers for ROOTS."
  (let ((sessions nil)
        (proj-bufs (make-hash-table :test #'equal))
        (proj-ghostel (make-hash-table :test #'equal))
        (proj-cider (make-hash-table :test #'equal))
        (proj-agent (make-hash-table :test #'equal)))
    (dolist (buf (buffer-list))
      (let ((name (buffer-name buf)))
        (unless (or (string-prefix-p " " name)
                    (string= name my-home-buffer-name))
          (with-current-buffer buf
            (let* ((dir (or (and buffer-file-name
                                 (file-name-directory buffer-file-name))
                            default-directory))
                   (root (my-home--match-project-root dir roots)))
              (cond
               ((derived-mode-p 'ghostel-mode)
                (let ((st (my-home--ghostel-state buf)))
                  (push (list :kind 'ghostel :buffer buf :project root :status st)
                        sessions)
                  (when root
                    (push (cons buf st) (gethash root proj-ghostel)))))
               ((derived-mode-p 'cider-repl-mode)
                (push (list :kind 'cider :buffer buf :project root) sessions)
                (when root
                  (push buf (gethash root proj-cider))))
               ((derived-mode-p 'agent-shell-mode)
                (push (list :kind 'agent :buffer buf :project root) sessions)
                (when root
                  (push buf (gethash root proj-agent))))
               ((and root (or buffer-file-name (derived-mode-p 'dired-mode)))
                (push buf (gethash root proj-bufs)))))))))
    (list :sessions (nreverse sessions)
          :proj-bufs proj-bufs
          :proj-ghostel proj-ghostel
          :proj-cider proj-cider
          :proj-agent proj-agent)))

(defun my-home--status-face (state)
  "Return face for Ghostel urgency STATE."
  (pcase state
    ((or 'blocked 'error) 'error)
    ('done                'warning)
    ('working             'success)
    (_                    'shadow)))

(defun my-home--format-project-badges (root live)
  "Return inline live session/buffer badges for project ROOT from LIVE."
  (let* ((bufs (gethash root (plist-get live :proj-bufs)))
         (ghostels (gethash root (plist-get live :proj-ghostel)))
         (ciders (gethash root (plist-get live :proj-cider)))
         (agents (gethash root (plist-get live :proj-agent)))
         (badges nil))
    (when bufs
      (push (propertize (format "[%d buf]" (length bufs)) 'face 'shadow) badges))
    (when ghostels
      (let* ((st (cl-find-if
                  (lambda (priority)
                    (cl-some (lambda (x) (eq (cdr x) priority)) ghostels))
                  '(blocked error done working)))
             (label (if (memq st '(blocked error done))
                        (format "[G:%s]" st)
                      (format "[G%s]" (if (> (length ghostels) 1)
                                          (number-to-string (length ghostels))
                                        "")))))
        (push (propertize label 'face (if st (my-home--status-face st) 'shadow))
              badges)))
    (when ciders
      (push (propertize "[REPL]" 'face 'font-lock-type-face) badges))
    (when agents
      (push (propertize "[AI]" 'face 'font-lock-keyword-face) badges))
    (string-join (nreverse badges) " ")))

;;;; Rendering

(defun my-home--insert-banner (roots live)
  "Insert compact top banner summarizing ROOTS and LIVE sessions."
  (let* ((sessions (plist-get live :sessions))
         (n-ghostel (cl-count 'ghostel sessions :key (lambda (s) (plist-get s :kind))))
         (n-cider   (cl-count 'cider   sessions :key (lambda (s) (plist-get s :kind))))
         (n-agent   (cl-count 'agent   sessions :key (lambda (s) (plist-get s :kind))))
         (parts (delq nil
                      (list (format "%d %s" (length roots)
                                    (if (= (length roots) 1) "project" "projects"))
                            (when (> n-ghostel 0)
                              (format "%d %s" n-ghostel
                                      (if (= n-ghostel 1) "terminal" "terminals")))
                            (when (> n-cider 0)
                              (format "%d %s" n-cider
                                      (if (= n-cider 1) "REPL" "REPLs")))
                            (when (> n-agent 0)
                              (format "%d %s" n-agent
                                      (if (= n-agent 1) "agent" "agents")))
                            (format "Emacs %s" emacs-version)))))
    (insert (my-home--icon 'codicon "nf-cod-home" 'font-lock-keyword-face)
            (propertize "Mission Control" 'face '(bold magit-section-heading))
            "   "
            (propertize (string-join parts " · ") 'face 'shadow)
            "\n\n")))

(defun my-home--insert-projects (roots live)
  "Insert the Projects section for ROOTS using LIVE state."
  (magit-insert-section (my-home-group-section 'projects)
    (magit-insert-heading
      (concat (my-home--icon 'octicon "nf-oct-repo" 'magit-section-heading)
              "Projects"
              (propertize (format " (%d)" (length roots)) 'face 'shadow)))
    (if (null roots)
        (insert "  " (propertize "No known projects yet. Press + or use SPC p p to add one." 'face 'shadow) "\n")
      (let* ((max-name (min 28 (max 16 (apply #'max (mapcar (lambda (r)
                                                              (length (my-home--project-name r)))
                                                            roots)))))
             (name-fmt (format "%%-%ds" (+ max-name 2))))
        (dolist (root roots)
          (let* ((name (my-home--project-name root))
                 (info (gethash root my-home--vcs-cache))
                 (vcs-str (my-home--format-vcs info))
                 (badges (my-home--format-project-badges root live))
                 (bufs (nreverse (copy-sequence (gethash root (plist-get live :proj-bufs)))))
                 (desc (plist-get info :desc)))
            (magit-insert-section (my-home-project-section root t)
              (magit-insert-heading
                (concat "  "
                        (my-home--icon 'codicon "nf-cod-folder" 'font-lock-function-name-face)
                        (propertize (format name-fmt (truncate-string-to-width name max-name nil nil "…"))
                                    'face 'bold)
                        (format "%-30s" vcs-str)
                        (if (string-empty-p badges) "" (concat " " badges))))
              (insert "      " (propertize (abbreviate-file-name root) 'face 'shadow) "\n")
              (when desc
                (insert "      " (propertize "desc: " 'face 'shadow)
                        (propertize (truncate-string-to-width desc 72 nil nil "…")
                                    'face 'font-lock-doc-face)
                        "\n"))
              (dolist (buf bufs)
                (magit-insert-section (my-home-buffer-section buf)
                  (insert "      "
                          (my-home--icon 'codicon "nf-cod-file" 'shadow)
                          (buffer-name buf)
                          "\n"))))))))
    (insert "\n")))

(defun my-home--insert-sessions (live)
  "Insert the Active Sessions section from LIVE if any sessions exist."
  (when-let* ((sessions (plist-get live :sessions)))
    (magit-insert-section (my-home-group-section 'sessions)
      (magit-insert-heading
        (concat (my-home--icon 'codicon "nf-cod-terminal" 'magit-section-heading)
                "Active Sessions"
                (propertize (format " (%d)" (length sessions)) 'face 'shadow)))
      (dolist (s sessions)
        (let* ((kind (plist-get s :kind))
               (buf (plist-get s :buffer))
               (root (plist-get s :project))
               (st (plist-get s :status))
               (tag (pcase kind
                      ('ghostel (propertize "ghostel" 'face 'font-lock-string-face))
                      ('cider   (propertize "cider  " 'face 'font-lock-type-face))
                      ('agent   (propertize "agent  " 'face 'font-lock-keyword-face))))
               (st-str (when st
                         (concat " " (propertize (format "[%s]" st)
                                                 'face (my-home--status-face st)))))
               (proj-str (when root
                           (concat "  " (propertize (my-home--project-name root) 'face 'shadow)))))
          (magit-insert-section (my-home-buffer-section buf)
            (insert "  " tag "  " (buffer-name buf) (or st-str "") (or proj-str "") "\n"))))
      (insert "\n"))))

(defun my-home--insert-recents ()
  "Insert the Recent Files section."
  (let (files)
    (cl-dolist (f recentf-list)
      (when (or (file-remote-p f) (file-exists-p f))
        (push f files)
        (when (>= (length files) my-home-recents-limit)
          (cl-return))))
    (setq files (nreverse files))
    (when files
      (magit-insert-section (my-home-group-section 'recents)
        (magit-insert-heading
          (concat (my-home--icon 'codicon "nf-cod-file" 'magit-section-heading)
                  "Recent Files"
                  (propertize (format " (%d)" (length files)) 'face 'shadow)))
        (dolist (file files)
          (let* ((dir-p (string-suffix-p "/" file))
                 (clean (directory-file-name file))
                 (base (concat (file-name-nondirectory clean) (if dir-p "/" "")))
                 (dir (abbreviate-file-name (or (file-name-directory clean) "")))
                 (icon (if dir-p
                           (my-home--icon 'codicon "nf-cod-folder" 'font-lock-function-name-face)
                         (my-home--icon 'file file))))
            (magit-insert-section (my-home-file-section file)
              (insert "  "
                      icon
                      base
                      "  "
                      (propertize dir 'face 'shadow)
                      "\n"))))
        (insert "\n")))))

(defun my-home--insert-bookmarks ()
  "Insert the Bookmarks section when bookmarks exist."
  (ignore-errors (bookmark-maybe-load-default-file))
  (let ((bms (seq-take (bookmark-all-names) my-home-bookmarks-limit)))
    (when bms
      (magit-insert-section (my-home-group-section 'bookmarks)
        (magit-insert-heading
          (concat (my-home--icon 'octicon "nf-oct-bookmark" 'magit-section-heading)
                  "Bookmarks"
                  (propertize (format " (%d)" (length bms)) 'face 'shadow)))
        (dolist (name bms)
          (let ((loc (ignore-errors (bookmark-get-filename name))))
            (magit-insert-section (my-home-bookmark-section name)
              (insert "  "
                      (my-home--icon 'octicon "nf-oct-bookmark" 'font-lock-constant-face)
                      name
                      (if loc
                          (concat "  " (propertize (abbreviate-file-name loc) 'face 'shadow))
                        "")
                      "\n"))))
        (insert "\n")))))

(defun my-home--insert-actions ()
  "Insert the Quick Actions section."
  (when my-home-quick-actions
    (magit-insert-section (my-home-group-section 'actions)
      (magit-insert-heading
        (concat (my-home--icon 'codicon "nf-cod-sparkle" 'magit-section-heading)
                "Quick Actions"))
      (dolist (entry my-home-quick-actions)
        (pcase-let ((`(,label ,icon ,cmd) entry))
          (magit-insert-section (my-home-action-section cmd)
            (insert "  "
                    (my-home--icon 'codicon icon 'font-lock-keyword-face)
                    label
                    "\n"))))
      (insert "\n"))))

(defun my-home--render (&optional preserve-point)
  "Render `*home*' buffer contents.
When PRESERVE-POINT is non-nil, restore line, column, and window scroll."
  (let* ((line (and preserve-point (line-number-at-pos)))
         (col (and preserve-point (current-column)))
         (win (get-buffer-window (current-buffer)))
         (win-start (and preserve-point win (window-start win)))
         (roots (my-home--known-projects))
         (live (my-home--collect-live-state roots))
         (inhibit-read-only t))
    (erase-buffer)
    (magit-insert-section (my-home-root-section)
      (my-home--insert-banner roots live)
      (my-home--insert-projects roots live)
      (my-home--insert-sessions live)
      (my-home--insert-recents)
      (my-home--insert-bookmarks)
      (my-home--insert-actions))
    (cond
     (preserve-point
      (goto-char (point-min))
      (forward-line (1- (or line 1)))
      (move-to-column (or col 0))
      (when (and win win-start)
        (set-window-start win (min win-start (point-max)) t)))
     (t
      (goto-char (point-min))
      ;; Land directly on the first project row when available.
      (when (re-search-forward "^  [^ \n]" nil t)
        (beginning-of-line))))
    (magit-section-update-highlight)))

;;;; Context Resolution & Actions

(defun my-home--project-at-point ()
  "Return normalized project root for the section at point, or nil."
  (let ((sec (magit-current-section))
        (found nil))
    (while (and sec (not found))
      (cond
       ((cl-typep sec 'my-home-project-section)
        (setq found (oref sec value)))
       ((cl-typep sec 'my-home-buffer-section)
        (let ((buf (oref sec value)))
          (when (buffer-live-p buf)
            (setq found (my-home--match-project-root
                         (buffer-local-value 'default-directory buf)
                         (my-home--known-projects)))))))
      (setq sec (oref sec parent)))
    found))

(defun my-home--require-project-at-point ()
  "Return project root at point or signal a user error."
  (or (my-home--project-at-point)
      (user-error "No project at point")))

(defun my-home-open-at-point (&optional other-window)
  "Open the item at point.  With prefix arg OTHER-WINDOW, use another window."
  (interactive "P")
  (let ((sec (magit-current-section)))
    (cond
     ((cl-typep sec 'my-home-project-section)
      (let ((default-directory (oref sec value)))
        (project-switch-project default-directory)))
     ((cl-typep sec 'my-home-buffer-section)
      (let ((buf (oref sec value)))
        (if (buffer-live-p buf)
            (if other-window (pop-to-buffer buf) (switch-to-buffer buf))
          (user-error "Buffer is no longer live (press g to refresh)"))))
     ((cl-typep sec 'my-home-file-section)
      (let ((file (oref sec value)))
        (if other-window (find-file-other-window file) (find-file file))))
     ((cl-typep sec 'my-home-bookmark-section)
      (let ((name (oref sec value)))
        (if other-window
            (bookmark-jump-other-window name)
          (bookmark-jump name))))
     ((cl-typep sec 'my-home-action-section)
      (let ((cmd (oref sec value)))
        (if (commandp cmd) (call-interactively cmd) (funcall cmd))))
     ((cl-typep sec 'my-home-group-section)
      (magit-section-toggle sec))
     (t
      (user-error "Nothing actionable at point")))))

(defun my-home-open-other-window ()
  "Open the item at point in another window."
  (interactive)
  (my-home-open-at-point t))

(defun my-home--jump-candidates (&optional beg end)
  "Return visible actionable item start positions in the current window.
Optional BEG and END bound the scan region."
  (let ((win (selected-window))
        (start (or beg (window-start)))
        (limit (or end (window-end (selected-window) t)))
        cands)
    (save-excursion
      (goto-char start)
      (beginning-of-line)
      (while (and (< (point) limit) (not (eobp)))
        (when (and (>= (point) start)
                   (not (invisible-p (point))))
          (let ((sec (magit-current-section)))
            (when (and sec
                       (= (point) (oref sec start))
                       (or (cl-typep sec 'my-home-project-section)
                           (cl-typep sec 'my-home-buffer-section)
                           (cl-typep sec 'my-home-file-section)
                           (cl-typep sec 'my-home-bookmark-section)
                           (cl-typep sec 'my-home-action-section)))
              (push (cons (point) win) cands))))
        (forward-line 1)))
    (nreverse cands)))

(defun my-home-jump ()
  "Jump to a visible actionable item in `*home*' via Avy."
  (interactive)
  (require 'avy)
  (let ((cands (my-home--jump-candidates)))
    (if (null cands)
        (user-error "No visible items to jump to")
      (let ((avy-all-windows nil)
            (avy-action nil)
            (avy-command 'my-home-jump))
        (avy-process cands))
      (magit-section-update-highlight))))

(defmacro my-home--with-project-at-point (&rest body)
  "Evaluate BODY in the project at point with `default-directory' overridden."
  (declare (indent 0))
  `(let* ((default-directory (my-home--require-project-at-point))
          (project-current-directory-override default-directory))
     ,@body))

(defun my-home-project-find-file ()
  "Run `project-find-file' in the project at point."
  (interactive)
  (my-home--with-project-at-point (project-find-file)))

(defun my-home-project-notes ()
  "Open or create a Markdown note in the project at point."
  (interactive)
  (my-home--with-project-at-point (my-notes-find)))

(defun my-home-project-notes-heading ()
  "Search and jump to a Markdown heading in the project at point."
  (interactive)
  (my-home--with-project-at-point (my-notes-find-heading)))

(defun my-home-project-notes-ripgrep ()
  "Search Markdown notes in the project at point."
  (interactive)
  (my-home--with-project-at-point (my-notes-ripgrep)))

(defun my-home-project-vcs ()
  "Open Majutsu (for `.jj') or Magit (for `.git') in the project at point."
  (interactive)
  (let ((root (my-home--require-project-at-point)))
    (cond
     ((file-directory-p (expand-file-name ".jj" root))
      (majutsu-log root))
     ((file-exists-p (expand-file-name ".git" root))
      (magit-status-setup-buffer root))
     (t
      (user-error "No .jj or .git repository in %s" (abbreviate-file-name root))))))

(defun my-home-project-ghostel (&optional new)
  "Switch to or start a Ghostel terminal in the project at point.
With prefix arg NEW, always spawn a new Ghostel terminal."
  (interactive "P")
  (my-home--with-project-at-point
    (if new (ghostel-project-new) (ghostel-project))))

(defun my-home-project-ghostel-new ()
  "Spawn a new Ghostel terminal in the project at point."
  (interactive)
  (my-home-project-ghostel t))

(defun my-home-project-dired ()
  "Open Dired/Dirvish at the project root at point."
  (interactive)
  (dired (my-home--require-project-at-point)))

(defun my-home-project-buffer ()
  "Run `consult-project-buffer' for the project at point."
  (interactive)
  (my-home--with-project-at-point (consult-project-buffer)))

(defun my-home-project-overview ()
  "Browse buffers and files for the project at point."
  (interactive)
  (my-home--with-project-at-point (project-overview)))

(defun my-home-project-ripgrep ()
  "Run `consult-ripgrep' in the project at point."
  (interactive)
  (consult-ripgrep (my-home--require-project-at-point)))

(defun my-home-project-cider ()
  "Switch to an existing CIDER REPL for the project at point, or jack in."
  (interactive)
  (let* ((root (my-home--require-project-at-point))
         (repl (seq-find
                (lambda (buf)
                  (with-current-buffer buf
                    (and (derived-mode-p 'cider-repl-mode)
                         (equal root (my-home--match-project-root
                                      default-directory (list root))))))
                (buffer-list))))
    (if repl
        (switch-to-buffer repl)
      (let ((default-directory root))
        (call-interactively #'cider-jack-in)))))

(defun my-home-project-agent-shell ()
  "Open `agent-shell' in the project at point."
  (interactive)
  (my-home--with-project-at-point (call-interactively #'agent-shell)))

(defun my-home--known-root-matches (root)
  "Return entries from `project-known-project-roots' matching normalized ROOT."
  (cl-loop for known in (project-known-project-roots)
           when (if (file-remote-p root)
                    (equal (file-name-as-directory known) root)
                  (and (not (file-remote-p known))
                       (equal (my-home--normalize-dir known) root)))
           collect known))

(defun my-home-add-project (dir)
  "Remember the project at DIR and refresh Mission Control.
If DIR has no recognized VCS or `.project' root, offer to create an
empty `.project' marker file."
  (interactive (list (read-directory-name "Add project directory: ")))
  (let* ((dir (if (file-remote-p dir)
                  (file-name-as-directory dir)
                (my-home--normalize-dir dir)))
         (pr (or (project-current nil dir)
                 (and (not (file-remote-p dir))
                      (y-or-n-p (format "No VCS root in %s. Create .project marker? "
                                        (abbreviate-file-name dir)))
                      (progn
                        (write-region "" nil (expand-file-name ".project" dir) nil 'silent)
                        (when (fboundp 'project--clear-cache)
                          (project--clear-cache))
                        (project-current nil dir)))
                 (user-error "No project found in %s" (abbreviate-file-name dir))))
         (root (if (file-remote-p (project-root pr))
                   (file-name-as-directory (project-root pr))
                 (my-home--normalize-dir (project-root pr)))))
    (project-remember-project pr)
    (unless (my-home--known-root-matches root)
      (user-error "Project %s is excluded by `project-list-exclude'"
                  (abbreviate-file-name root)))
    (my-home--probe-vcs root my-home--vcs-generation)
    (when-let* ((buf (get-buffer my-home-buffer-name)))
      (with-current-buffer buf
        (when (derived-mode-p 'my-home-mode)
          (my-home--render t))))
    (message "Remembered project %s" (abbreviate-file-name root))))

(defun my-home-delete-at-point ()
  "Forget the project or delete the bookmark at point."
  (interactive)
  (let ((sec (magit-current-section)))
    (cond
     ((cl-typep sec 'my-home-project-section)
      (let ((root (oref sec value)))
        (when (y-or-n-p (format "Forget project %s? " (abbreviate-file-name root)))
          (dolist (entry (or (my-home--known-root-matches root)
                             (list (if (file-remote-p root)
                                       root
                                     (abbreviate-file-name root)))))
            (project-forget-project entry))
          (remhash root my-home--vcs-cache)
          (my-home--render t))))
     ((cl-typep sec 'my-home-bookmark-section)
      (let ((name (oref sec value)))
        (when (y-or-n-p (format "Delete bookmark %s? " name))
          (bookmark-delete name)
          (my-home--render t))))
     (t
      (user-error "Nothing removable at point")))))

(defun my-home-kill-at-point ()
  "Kill the live buffer at point."
  (interactive)
  (let ((sec (magit-current-section)))
    (if (cl-typep sec 'my-home-buffer-section)
        (let ((buf (oref sec value)))
          (when (and (buffer-live-p buf)
                     (y-or-n-p (format "Kill buffer %s? " (buffer-name buf))))
            (kill-buffer buf)
            (my-home--render t)))
      (user-error "No buffer at point"))))

(defun my-home--help-string ()
  "Build compact key summary dynamically from `my-home-mode-map'."
  (substitute-command-keys
   (concat "\\<my-home-mode-map>"
           "\\[my-home-open-at-point] open"
           " | \\[my-home-jump] jump"
           " | \\[my-home-project-overview] overview"
           " | \\[my-home-project-find-file] file"
           " | \\[my-home-project-notes]/\\[my-home-project-notes-ripgrep] notes"
           " | \\[my-home-project-notes-heading] headings"
           " | \\[my-home-project-vcs] vcs"
           " | \\[my-home-project-ghostel]/\\[my-home-project-ghostel-new] ghostel"
           " | \\[my-home-project-dired] dired"
           " | \\[my-home-project-buffer] bufs"
           " | \\[my-home-project-ripgrep] rg"
           " | \\[my-home-project-cider] cider"
           " | \\[my-home-project-agent-shell] agent"
           " | \\[my-home-add-project] add"
           " | \\[my-home-delete-at-point] forget"
           " | \\[my-home-kill-at-point] kill"
           " | \\[magit-section-toggle] fold"
           " | \\[my-home-refresh] refresh"
           " | \\[quit-window] quit"
           " (\\[describe-mode] / C-u \\[my-home-help] full)")
   t))

(defconst my-home--header-line-templates
  '("\\[my-home-open-at-point] open · \\[my-home-jump] jump · \\[my-home-project-overview] overview · \\[my-home-project-find-file] file · \\[my-home-project-notes]/\\[my-home-project-notes-ripgrep] notes · \\[my-home-project-notes-heading] headings · \\[my-home-project-vcs] vcs · \\[my-home-project-ghostel] ghostel · \\[my-home-project-dired] dired · \\[my-home-project-ripgrep] rg · \\[magit-section-toggle] fold · \\[my-home-refresh] refresh · \\[my-home-help] help"
    "\\[my-home-open-at-point] open · \\[my-home-jump] jump · \\[my-home-project-overview] overview · \\[my-home-project-find-file] file · \\[my-home-project-notes]/\\[my-home-project-notes-ripgrep] notes · \\[my-home-project-notes-heading] headings · \\[my-home-project-vcs] vcs · \\[my-home-project-dired] dired · \\[my-home-project-ripgrep] rg · \\[magit-section-toggle] fold · \\[my-home-refresh] refresh · \\[my-home-help] help"
    "\\[my-home-open-at-point] open · \\[my-home-jump] jump · \\[my-home-project-overview] overview · \\[my-home-project-find-file] file · \\[my-home-project-notes]/\\[my-home-project-notes-ripgrep] notes · \\[my-home-project-vcs] vcs · \\[my-home-project-dired] dired · \\[my-home-project-ripgrep] rg · \\[magit-section-toggle] fold · \\[my-home-refresh] refresh · \\[my-home-help] help"
    "\\[my-home-open-at-point] open · \\[my-home-jump] jump · \\[my-home-project-overview] overview · \\[my-home-project-find-file] file · \\[my-home-project-notes]/\\[my-home-project-notes-ripgrep] notes · \\[my-home-project-vcs] vcs · \\[magit-section-toggle] fold · \\[my-home-help] help"
    "\\[my-home-open-at-point] open · \\[my-home-jump] jump · \\[my-home-project-find-file] file · \\[my-home-project-notes]/\\[my-home-project-notes-ripgrep] notes · \\[my-home-help] help"
    "\\[my-home-open-at-point] open · \\[my-home-jump] jump · \\[my-home-help] help")
  "Responsive header-line hint templates, widest to narrowest.")

(defun my-home--header-line (&optional width)
  "Build responsive header-line hint string dynamically from `my-home-mode-map'.
When WIDTH is non-nil, choose the widest tier that fits WIDTH columns;
otherwise use `(window-width)'."
  (let* ((avail (or width (window-width)))
         (tiers (mapcar (lambda (tmpl)
                          (substitute-command-keys
                           (concat " \\<my-home-mode-map>" tmpl)
                           t))
                        my-home--header-line-templates)))
    (or (seq-find (lambda (s) (<= (string-width s) avail)) tiers)
        (car (last tiers)))))

(defun my-home-help (&optional full)
  "Echo a compact key summary.  With FULL (`C-u'), run `describe-mode'."
  (interactive "P")
  (if full
      (describe-mode)
    (message "%s" (my-home--help-string))))

;;;; Mode & Entry Points

(defvar-keymap my-home-mode-map
  :parent magit-section-mode-map
  "RET"       #'my-home-open-at-point
  "<mouse-1>" #'my-home-open-at-point
  ";"         #'my-home-jump
  "o"         #'my-home-project-overview
  "f"         #'my-home-project-find-file
  "n"         #'my-home-project-notes
  "N"         #'my-home-project-notes-ripgrep
  "h"         #'my-home-project-notes-heading
  "H"         #'describe-mode
  "v"         #'my-home-project-vcs
  "t"         #'my-home-project-ghostel
  "T"         #'my-home-project-ghostel-new
  "d"         #'my-home-project-dired
  "b"         #'my-home-project-buffer
  "s"         #'my-home-project-ripgrep
  "c"         #'my-home-project-cider
  "a"         #'my-home-project-agent-shell
  "+"         #'my-home-add-project
  "D"         #'my-home-delete-at-point
  "X"         #'my-home-kill-at-point
  "g"         #'my-home-refresh
  "q"         #'quit-window
  "?"         #'my-home-help)

(define-derived-mode my-home-mode magit-section-mode "Home"
  "Major mode for the Mission Control home buffer."
  (setq-local default-directory (my-home--default-directory))
  (setq-local global-hl-line-mode nil)
  (setq-local revert-buffer-function (lambda (_ignore _noconfirm) (my-home-refresh)))
  (setq-local header-line-format
              '(:eval (propertize (my-home--header-line) 'face 'shadow))))

;;;###autoload
(defun my-home-refresh ()
  "Refresh Mission Control and re-probe VCS status asynchronously."
  (interactive)
  (when-let* ((buf (get-buffer my-home-buffer-name)))
    (with-current-buffer buf
      (unless (derived-mode-p 'my-home-mode)
        (my-home-mode))
      (setq my-home--vcs-generation (1+ my-home--vcs-generation))
      (my-home--cancel-all-vcs-processes)
      (let ((gen my-home--vcs-generation))
        (dolist (root (my-home--known-projects))
          (my-home--probe-vcs root gen)))
      (my-home--render (called-interactively-p 'any)))))

;;;###autoload
(defun my-home-open ()
  "Create, refresh, and return the Mission Control buffer.
Suitable for `initial-buffer-choice'."
  (let* ((default-directory (my-home--default-directory))
         (buf (get-buffer-create my-home-buffer-name)))
    (with-current-buffer buf
      (unless (derived-mode-p 'my-home-mode)
        (my-home-mode))
      (my-home-refresh))
    buf))

;;;###autoload
(defun my-home ()
  "Open and display the Mission Control buffer."
  (interactive)
  (switch-to-buffer (my-home-open)))

(provide 'my-home)
;;; my-home.el ends here
