;;; my-home-test.el --- Mission Control project management tests -*- lexical-binding: t; -*-

;; From ~/.emacs.d:
;; emacs -Q --batch \
;;   --eval '(dolist (d (directory-files "elpaca/builds" t "^[^.]")) (add-to-list (quote load-path) d))' \
;;   -L lisp -l test/my-home-test.el -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'cl-lib)
(require 'my-home)

(defvar nrepl-project-dir)
(declare-function cider-repl-mode "cider-repl" ())

(defmacro my-home-test--with-env (&rest body)
  "Run BODY with isolated project list, home buffer, and fake HOME directory."
  (declare (indent 0))
  `(let* ((tmp (file-name-as-directory (file-truename (make-temp-file "home-test-" t))))
          (home (file-name-as-directory (expand-file-name "fakehome" tmp)))
          (process-environment (cons (concat "HOME=" (directory-file-name home))
                                     process-environment))
          (abbreviated-home-dir nil)
          (project-list-file (expand-file-name "project-list.el" tmp))
          (project--list nil)
          (project-vc-extra-root-markers '(".project"))
          (project-list-exclude nil)
          (my-home-buffer-name "*home-test*")
          (my-home-vcs-async nil)
          (my-home--vcs-cache (make-hash-table :test #'equal)))
     (make-directory home t)
     (unwind-protect
         (progn ,@body)
       (when-let* ((buf (get-buffer my-home-buffer-name)))
         (kill-buffer buf))
       (delete-directory tmp t))))

(ert-deftest my-home-forget-abbreviated-home-project ()
  "Pressing `D' in `*home*' forgets a project stored with `~/' in `project--list'."
  (my-home-test--with-env
    (let ((proj (file-name-as-directory (expand-file-name "Notes" home))))
      (make-directory proj t)
      (write-region "" nil (expand-file-name ".project" proj) nil 'silent)
      (project-remember-project (project-current nil proj))
      ;; Confirm `project.el' stored the abbreviated `~/' form.
      (should (equal (project-known-project-roots) '("~/Notes/")))
      (with-current-buffer (my-home-open)
        (should (equal (my-home--project-at-point) proj))
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
          (my-home-delete-at-point))
        (should (null (project-known-project-roots)))
        (should (null (my-home--known-projects)))))))

(ert-deftest my-home-add-project-existing-and-new-marker ()
  "`my-home-add-project' remembers existing projects and can create `.project'."
  (my-home-test--with-env
    (let ((existing (file-name-as-directory (expand-file-name "Notes" home)))
          (plain (file-name-as-directory (expand-file-name "Plain" home))))
      (make-directory existing t)
      (make-directory plain t)
      (write-region "" nil (expand-file-name ".project" existing) nil 'silent)
      (with-current-buffer (my-home-open)
        (my-home-add-project existing)
        (should (member "~/Notes/" (project-known-project-roots)))
        (should (string-search "Notes" (buffer-string)))
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
          (my-home-add-project plain))
        (should (file-exists-p (expand-file-name ".project" plain)))
        (should (member "~/Plain/" (project-known-project-roots)))
        (should (string-search "Plain" (buffer-string)))))))

(ert-deftest my-home-ret-switches-and-o-opens-project-overview ()
  "RET switches projects and o opens the overview for the project at point."
  (should (eq (keymap-lookup my-home-mode-map "o") #'my-home-project-overview))
  (should (eq (keymap-lookup my-home-mode-map "b") #'my-home-project-buffer))
  (my-home-test--with-env
    (let ((proj (file-name-as-directory (expand-file-name "Notes" home)))
          called-dir)
      (make-directory proj t)
      (write-region "" nil (expand-file-name ".project" proj) nil 'silent)
      (project-remember-project (project-current nil proj))
      (with-current-buffer (my-home-open)
        (should (equal (my-home--project-at-point) proj))
        (cl-letf (((symbol-function 'project-switch-project)
                   (lambda (dir) (setq called-dir dir))))
          (my-home-open-at-point))
        (should (equal called-dir proj))
        (let ((project-current-directory-override home)
              overview-dir)
          (cl-letf (((symbol-function 'project-overview)
                     (lambda ()
                       (should (equal default-directory proj))
                       (setq overview-dir project-current-directory-override))))
            (call-interactively (local-key-binding "o")))
          (should (equal overview-dir proj))
          (should (equal project-current-directory-override home)))))))

(ert-deftest my-home-project-notes-bindings ()
  "`n', `N', and `h' run note commands in the project at point; `H' runs `describe-mode'."
  (should (eq (keymap-lookup my-home-mode-map "n") #'my-home-project-notes))
  (should (eq (keymap-lookup my-home-mode-map "N") #'my-home-project-notes-ripgrep))
  (should (eq (keymap-lookup my-home-mode-map "h") #'my-home-project-notes-heading))
  (should (eq (keymap-lookup my-home-mode-map "H") #'describe-mode))
  (my-home-test--with-env
    (let ((proj (file-name-as-directory (expand-file-name "Notes" home)))
          find-dir
          rg-dir
          heading-dir)
      (make-directory proj t)
      (write-region "" nil (expand-file-name ".project" proj) nil 'silent)
      (project-remember-project (project-current nil proj))
      (with-current-buffer (my-home-open)
        (should (eq (local-key-binding "h") #'my-home-project-notes-heading))
        (should (eq (local-key-binding "H") #'describe-mode))
        (cl-letf (((symbol-function 'my-notes-find)
                   (lambda () (setq find-dir default-directory)))
                  ((symbol-function 'my-notes-ripgrep)
                   (lambda () (setq rg-dir default-directory)))
                  ((symbol-function 'my-notes-find-heading)
                   (lambda () (setq heading-dir default-directory))))
          (my-home-project-notes)
          (my-home-project-notes-ripgrep)
          (my-home-project-notes-heading))
        (should (equal find-dir proj))
        (should (equal rg-dir proj))
        (should (equal heading-dir proj))))))

(ert-deftest my-home-jump-candidates-only-actionable-items ()
  "`my-home--jump-candidates' labels only visible actionable sections."
  (should (eq (keymap-lookup my-home-mode-map ";") #'my-home-jump))
  (my-home-test--with-env
    (let ((proj (file-name-as-directory (expand-file-name "Notes" home)))
          (recentf-list nil)
          (my-home-quick-actions '(("Scratch buffer" "nf-cod-edit" scratch-buffer))))
      (make-directory proj t)
      (write-region "" nil (expand-file-name ".project" proj) nil 'silent)
      (project-remember-project (project-current nil proj))
      (with-current-buffer (my-home-open)
        ;; Expand the project so its non-actionable path line becomes visible.
        (magit-section-show (magit-current-section))
        (let* ((cands (my-home--jump-candidates (point-min) (point-max)))
               (lines (mapcar (lambda (c)
                                (save-excursion
                                  (goto-char (car c))
                                  (string-trim
                                   (buffer-substring-no-properties
                                    (line-beginning-position)
                                    (line-end-position)))))
                              cands)))
          ;; Should include the project row and quick action, not banner, group
          ;; headings, blank lines, or the expanded project path line.
          (should (= (length lines) 2))
          (should (string-search "Notes" (nth 0 lines)))
          (should (string-search "Scratch buffer" (nth 1 lines))))))))

(ert-deftest my-home-header-line-responsive ()
  "`my-home--header-line' selects the widest tier fitting the available width."
  (let ((xwide (my-home--header-line 130))
        (wide (my-home--header-line 120))
        (std  (my-home--header-line 80))
        (narrow (my-home--header-line 50))
        (tiny (my-home--header-line 30)))
    (should (<= (string-width xwide) 130))
    (should (<= (string-width wide) 120))
    (should (<= (string-width std) 80))
    (should (<= (string-width narrow) 50))
    (should (<= (string-width tiny) 30))
    (should (string-search "h headings" xwide))
    (should (string-search "g refresh" wide))
    (should (string-search "n/N notes" std))
    (should (string-search "o overview" std))
    (should (string-search "; jump" std))
    (should (string-search "n/N notes" narrow))
    (should-not (string-search "v vcs" narrow))
    (should (string-search "; jump" tiny))))

(ert-deftest my-home-vcs-stderr-tabs-and-cancellation ()
  "VCS probes isolate stderr, preserve JJ tabs, and cancel superseded processes."
  ;; JJ descriptions containing tabs must not be truncated.
  (let ((parsed (my-home--parse-jj-output "abcd1234\tmain\tdirty\t\tfirst\tsecond\tthird\n")))
    (should (eq (plist-get parsed :state) 'ok))
    (should (equal (plist-get parsed :desc) "first\tsecond\tthird")))
  ;; Git stderr warnings must not be miscounted as dirty files.
  (my-home-test--with-env
    (let* ((my-home--vcs-processes (make-hash-table :test #'equal))
           (my-home-vcs-timeout 5)
           (gen my-home--vcs-generation)
           (sh (or (executable-find "sh") "/bin/sh")))
      (my-home--start-vcs-process
       home gen 'git
       (list sh "-c" "echo 'warning: bogus stderr line' >&2; printf '# branch.head main\\n'")
       #'my-home--parse-git-status)
      (let ((deadline (+ (float-time) 3.0)))
        (while (and (gethash home my-home--vcs-processes) (< (float-time) deadline))
          (accept-process-output nil 0.02)))
      (let ((info (gethash home my-home--vcs-cache)))
        (should (eq (plist-get info :state) 'ok))
        (should (equal (plist-get info :branch) "main"))
        (should (= (plist-get info :dirty-count) 0)))
      ;; Starting a second probe cancels an earlier still-running probe.
      (my-home--start-vcs-process
       home gen 'git (list sh "-c" "sleep 10") #'my-home--parse-git-status)
      (let ((first-proc (gethash home my-home--vcs-processes)))
        (should (process-live-p first-proc))
        (my-home--cancel-all-vcs-processes)
        (should-not (process-live-p first-proc))
        (should (= (hash-table-count my-home--vcs-processes) 0))))))

(ert-deftest my-home-project-badges-buffers-and-cider ()
  "Project badges display open buffer counts and active CIDER REPL indicators."
  (let* ((root "/tmp/proj/")
         (proj-bufs (make-hash-table :test #'equal))
         (proj-cider (make-hash-table :test #'equal))
         (live (list :proj-bufs proj-bufs :proj-cider proj-cider)))
    (should (equal (my-home--format-project-badges root live) ""))
    (puthash root '(b1 b2) proj-bufs)
    (should (equal (substring-no-properties
                    (my-home--format-project-badges root live))
                   "[2 buf]"))
    (puthash root '(repl1) proj-cider)
    (should (equal (substring-no-properties
                    (my-home--format-project-badges root live))
                   "[2 buf] [REPL]"))
    (should-not (keymap-lookup my-home-mode-map "t"))
    (should-not (keymap-lookup my-home-mode-map "T"))
    (should-not (keymap-lookup my-home-mode-map "a"))
    (should-not (cl-some (lambda (entry) (memq (nth 2 entry) '(ghostel agent-shell)))
                         my-home-quick-actions))))

(ert-deftest my-home-nested-buffer-resolves-parent-project-without-stat ()
  "Nested project buffers resolve their parent project section without calling `my-home--known-projects'."
  (should-not (fboundp 'my-home-open-other-window))
  (my-home-test--with-env
    (let* ((proj (file-name-as-directory (expand-file-name "Notes" home)))
           (note (expand-file-name "readme.md" proj))
           buf)
      (make-directory proj t)
      (write-region "" nil (expand-file-name ".project" proj) nil 'silent)
      (write-region "# Hi\n" nil note nil 'silent)
      (project-remember-project (project-current nil proj))
      (setq buf (find-file-noselect note))
      (unwind-protect
          (with-current-buffer (my-home-open)
            (magit-section-show (magit-current-section))
            (search-forward "readme.md")
            (beginning-of-line)
            (cl-letf (((symbol-function 'my-home--known-projects)
                       (lambda () (error "Should not stat known projects for nested buffer"))))
              (should (equal (my-home--project-at-point) proj))))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(ert-deftest my-home-project-cider-uses-project-buffer-and-exact-live-repl ()
  "`my-home-project-cider' jacks in from `deps.edn' buffer and matches exact live REPLs."
  (require 'cider)
  (my-home-test--with-env
    (let* ((proj (file-name-as-directory (expand-file-name "Katak" home)))
           (sub (file-name-as-directory (expand-file-name "sub" proj)))
           (deps (expand-file-name "deps.edn" proj))
           (nested-repl (generate-new-buffer "*cider-repl sub*"))
           (dead-repl (generate-new-buffer "*cider-repl dead*"))
           (live-repl (generate-new-buffer "*cider-repl live*"))
           jack-in-buf
           jack-in-env-checked
           switched-buf)
      (make-directory sub t)
      (write-region "" nil (expand-file-name ".project" proj) nil 'silent)
      (write-region "{}\n" nil deps nil 'silent)
      (project-remember-project (project-current nil proj))
      (unwind-protect
          (progn
            ;; Nested subproject REPL and dead REPL must not match parent PROJ.
            (with-current-buffer nested-repl
              (cider-repl-mode)
              (setq default-directory sub
                    nrepl-project-dir sub))
            (with-current-buffer dead-repl
              (cider-repl-mode)
              (setq default-directory proj
                    nrepl-project-dir proj))
            (with-current-buffer (my-home-open)
              (cl-letf (((symbol-function 'get-buffer-process)
                         (lambda (buf) (and (eq buf nested-repl) 'fake-proc)))
                        ((symbol-function 'process-live-p)
                         (lambda (p) (eq p 'fake-proc)))
                        ((symbol-function 'my/env-require-ready)
                         (lambda (&optional prog)
                           (setq jack-in-env-checked (cons (buffer-file-name) prog))
                           t))
                        ((symbol-function 'cider-jack-in)
                         (lambda (&rest _)
                           (interactive)
                           (setq jack-in-buf (current-buffer)))))
                (my-home-project-cider))
              (should (buffer-live-p jack-in-buf))
              (should (equal (buffer-file-name jack-in-buf) deps))
              (should (equal jack-in-env-checked (cons deps "clojure")))

              ;; An exact-matching live REPL is switched to directly.
              (with-current-buffer live-repl
                (cider-repl-mode)
                (setq default-directory proj
                      nrepl-project-dir proj))
              (cl-letf (((symbol-function 'get-buffer-process)
                         (lambda (buf) (and (eq buf live-repl) 'live-proc)))
                        ((symbol-function 'process-live-p)
                         (lambda (p) (eq p 'live-proc)))
                        ((symbol-function 'switch-to-buffer)
                         (lambda (buf &rest _) (setq switched-buf buf))))
                (my-home-project-cider))
              (should (eq switched-buf live-repl))))
        (dolist (b (list nested-repl dead-repl live-repl (find-buffer-visiting deps)))
          (when (buffer-live-p b)
            (kill-buffer b)))))))

(provide 'my-home-test)
;;; my-home-test.el ends here
