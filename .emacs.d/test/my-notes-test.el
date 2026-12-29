;;; my-notes-test.el --- Project Markdown regression tests -*- lexical-binding: t; -*-

;; From ~/.emacs.d:
;; emacs -Q --batch -L lisp -L elpaca/builds/markdown-mode -L elpaca/builds/consult \
;;   -l test/my-notes-test.el -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'my-notes)
(require 'consult-xref)

(defun my-notes-test--write (relative text)
  (let ((file (expand-file-name relative)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file (insert text))
    file))

(defmacro my-notes-test--project (&rest body)
  "Run BODY in a fresh .project and clean up its files and buffers."
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (file-truename (make-temp-file "notes-" t))))
          (default-directory root)
          (project-vc-extra-root-markers '(".project"))
          (project-current-directory-override nil)
          (project-list-file (expand-file-name ".projects" root))
          (project--list nil)
          (auto-mode-alist (cons '("\\.md\\'" . gfm-mode) auto-mode-alist))
          (markdown-mode-hook '(my-notes-setup))
          (gfm-mode-hook nil)
          (xref-history-storage #'xref-global-history)
          (xref--history (cons nil nil))
          (make-backup-files nil))
     (save-window-excursion
       (unwind-protect
           (progn (my-notes-test--write ".project" "") ,@body)
         (dolist (buf (buffer-list))
           (when-let* ((name (buffer-file-name buf))
                       ((string-prefix-p root name)))
             (with-current-buffer buf (set-buffer-modified-p nil))
             (kill-buffer buf)))
         (delete-directory root t)))))

(ert-deftest my-notes-distinct-links-and-columns ()
  (my-notes-test--project
    (let* ((target (my-notes-test--write "a/manual.md" "[toc](#top)"))
           (line "é\t[wrong](../b/manual.md)[right](../a/manual.md#top)")
           (source (my-notes-test--write
                    "sub/from.md"
                    (concat line "\n[one](/a/manual.md) [two](../a/manual.md \"title\")\n"
                            "[other](../b/manual.md)\n  [ref]: ../a/manual.md#top\n"))))
      (my-notes-test--write "b/manual.md" "")
      (let ((items (my-notes--collect-backlinks root target)))
        (should (equal (mapcar (lambda (item)
                                 (let ((loc (xref-item-location item)))
                                   (should (equal (xref-file-location-file loc) source))
                                   (list (xref-location-line loc)
                                         (xref-file-location-column loc))))
                               items)
                       (list (list 1 (string-search "[right]" line))
                             '(2 0) '(2 20) '(4 2))))))))

(ert-deftest my-notes-follow-adjacent-backlink ()
  (my-notes-test--project
    (let* ((markdown-hide-urls t)
           (target (my-notes-test--write "b.md" "# Target\n"))
           (source (my-notes-test--write "from.md" "[A](a.md)[B](b.md)"))
           (item (car (my-notes--collect-backlinks root target))))
      (xref-pop-to-location item)
      (should (equal buffer-file-name source))
      (font-lock-ensure)
      (should (looking-at "\\[B\\]"))
      (markdown-follow-thing-at-point nil)
      (should (equal buffer-file-name target)))))

(ert-deftest my-notes-excludes-nonlinks-and-does-not-run-hooks ()
  (my-notes-test--project
    (let ((target (my-notes-test--write "t.md" ""))
          (markdown-mode-hook '((lambda () (error "Unexpected editing hook")))))
      (my-notes-test--write
       "from.md"
       (concat "![image](t.md) [web](https://example.com/t.md) [site](//host/t.md)\n"
               "`[inline](t.md)`\n\n~~~md\n[code](t.md)\n~~~\n\n"
               "```md\n[fenced](t.md)\n```\n\n    [indented](t.md)\n\n"
               "<!-- [comment](t.md) -->\n<!--\n[ref]: t.md\n-->\n"
               "[actual](t.md)\n"))
      (should (equal (mapcar #'xref-item-summary (my-notes--collect-backlinks root target))
                     '("[actual](t.md)"))))))

(ert-deftest my-notes-encoding-round-trip ()
  (my-notes-test--project
    (let ((source (my-notes-test--write "sub/from.md" "")))
      (dolist (name '("Plan #1.md" "01%20off.md" "api(2).md" "doc[1].md" "design+.md"
                      "café?.md" "one $two & three.md"))
        (let ((target (my-notes-test--write (concat "docs/" name) "# My [Title]\n")))
          (with-temp-buffer
            (gfm-mode)
            (setq buffer-file-name source)
            (cl-letf (((symbol-function 'my-notes--read-note)
                       (lambda (&rest _) (cons 'existing target))))
              (my-notes-insert-link))
            (goto-char 2)
            (should (equal (car (my-notes--resolve-link root source (markdown-link-url)))
                           target))
            (write-region (point-min) (point-max) source nil 'silent))
          (should (= 1 (length (my-notes--collect-backlinks root target)))))))))

(ert-deftest my-notes-reference-and-angle-destinations ()
  (my-notes-test--project
    (let* ((target (my-notes-test--write "docs/a b.md" "# Section\n"))
           (source (my-notes-test--write
                    "from.md" "[see][id]\n\n[id]: <docs/a b.md#section> \"title\"\n[x](<docs/a b.md> \"title\")\n")))
      (should (= 2 (length (my-notes--collect-backlinks root target))))
      (find-file source)
      (goto-char 2)
      (markdown-follow-thing-at-point nil)
      (should (equal buffer-file-name target))
      (xref-go-back)
      (should (equal buffer-file-name source))
      (should (= (point) 2))
      (search-forward "[x")
      (markdown-follow-thing-at-point nil)
      (should (equal buffer-file-name target)))))

(ert-deftest my-notes-canonical-paths-and-parentheses ()
  (my-notes-test--project
    (let ((target (my-notes-test--write "api(2).md" "# API\n")))
      (make-symbolic-link target "alias.md")
      (my-notes-test--write "from.md"
                            "[plain](api(2).md)\n[alias](alias.md)\n[split](\napi%282%29.md)\n")
      (should (= 3 (length (my-notes--collect-backlinks root target)))))))

(ert-deftest my-notes-follow-and-history ()
  (my-notes-test--project
    (let* ((source (my-notes-test--write "sub/from.md" "[go](/docs/Plan%20%231.md#foo_bar-1)"))
           (target (my-notes-test--write
                    "docs/Plan #1.md"
                    (concat "# Top\n\n~~~\n## Foo_bar\n~~~\n"
                            "<!--\n## Foo_bar\n-->\n## Foo_bar\n## Foo_bar ##\n"))))
      (find-file source)
      (goto-char 2)
      (markdown-follow-thing-at-point nil)
      (should (equal buffer-file-name target))
      (should (looking-at "## Foo_bar ##"))
      (should (my-notes--follow-link "#top"))
      (should (= (point) 1))
      (should (my-notes--follow-link "#missing"))
      (should (= (point) 1))
      (xref-go-back)
      (should (looking-at "## Foo_bar ##"))
      (xref-go-back)
      (should (equal buffer-file-name source))
      (should (= (point) 2))
      (should-not (car xref--history)))))

(ert-deftest my-notes-creation-region-and-stubs ()
  (my-notes-test--project
    (let ((source (my-notes-test--write "from.md" "my label"))
          (target (expand-file-name "docs/first-note.md")))
      (find-file source)
      (goto-char (point-min))
      (push-mark (point-max) t t)
      (let ((transient-mark-mode t))
        (cl-letf (((symbol-function 'my-notes--read-note)
                   (lambda (&rest _) '(new . "First Note"))))
          (my-notes-insert-link)))
      (should (equal (buffer-string) "[my label](docs/first-note.md)"))
      (my-notes--create-stub target "Overwrite")
      (should (equal (my-notes--heading-title target) "First Note"))
      (should-not (my-notes--collect-backlinks root target))
      (save-buffer)
      (should (= 1 (length (my-notes--collect-backlinks root target))))
      (erase-buffer)
      (should (= 1 (length (my-notes--collect-backlinks root target)))))))

(ert-deftest my-notes-project-boundaries ()
  (my-notes-test--project
    (my-notes-test--write "notes/first.md" "")
    (should (equal (car (my-notes--resolve-new-path root "Test"))
                   (expand-file-name "notes/test.md")))
    (make-symbolic-link ".." "escape")
    (dolist (input '("../outside" "escape/subdir/outside" " "))
      (should-error (my-notes--resolve-new-path root input) :type 'user-error))
    (find-file (my-notes-test--write "from.md" "[new](next/note.md)"))
    (should-error (my-notes--follow-link "escape/subdir/outside.md") :type 'user-error)
    (should-error (my-notes--follow-link "%2E%2E/outside-notes-test.md") :type 'user-error)
    (goto-char 2)
    (markdown-follow-thing-at-point nil)
    (should (equal (buffer-string) "# new\n\n"))
    (should-not (file-exists-p buffer-file-name))))

(ert-deftest my-notes-read-and-insert-use-same-title ()
  (my-notes-test--project
    (let* ((file (my-notes-test--write
                  "guide.md"
                  (concat "~~~\n# Example\n~~~\n\n<!--\n# Comment\n-->\n"
                          (make-string 3000 ?a) "\n\n# Actual Title ###\n")))
           (choice "Actual Title  guide.md"))
      (find-file (my-notes-test--write "sub/from.md" ""))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) choice)))
        (should (equal (my-notes--read-note root "Test: ") (cons 'existing file)))
        (my-notes-insert-link)
        (should (equal (buffer-string) "[Actual Title](../guide.md)"))
        (setq choice "guide.md")
        (should (equal (my-notes--read-note root "Test: ") (cons 'existing file)))
        (setq choice "Brand New")
        (should (equal (my-notes--read-note root "Test: ") '(new . "Brand New")))))))

(ert-deftest my-notes-search-and-discovery-scope ()
  (my-notes-test--project
    (skip-unless (executable-find "rg"))
    (my-notes-test--write ".gitignore" "ignored.md\n")
    (let ((target (my-notes-test--write "t.md" "# Target\n")))
      (dolist (file '("ok.md" "ignored.md" "other.txt" ".hidden.md" ".github/from.md"))
        (my-notes-test--write file "[needle](/t.md)\n"))
      (should (equal (my-notes--project-md-files root) '("ok.md" "t.md")))
      (should (= 1 (length (my-notes--collect-backlinks root target))))
      (dolist (consult-ripgrep-args '("rg --no-heading" ("rg" "--no-heading")))
        (cl-letf (((symbol-function 'consult-ripgrep)
                   (lambda (dir &rest _)
                     (let* ((default-directory dir)
                            (cmd (consult--build-args consult-ripgrep-args)))
                       (apply #'process-lines
                              (append cmd '("-l" "-e" "needle" ".")))))))
          (should (equal (my-notes-ripgrep) '("./ok.md"))))))))

(ert-deftest my-notes-pick-backlinks-and-go-back ()
  (my-notes-test--project
    (let* ((target (my-notes-test--write "t.md" "# Target\n"))
           (source (my-notes-test--write "from.md" "é [link](t.md)\n"))
           (choice "from.md:1:3  é [link](t.md)")
           (prompts 0))
      (find-file target)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (cl-incf prompts) choice)))
        (my-notes-backlinks)
        (should (= prompts 1))
        (should (equal buffer-file-name source))
        (should (looking-at "\\[link\\]"))
        (xref-go-back)
        (should (equal buffer-file-name target))
        (should-not (car xref--history))
        (my-notes-test--write "second.md" "[x](t.md) [y](t.md)\n")
        (setq choice "second.md:1:11  [x](t.md) [y](t.md)")
        (my-notes-backlinks)
        (should (= prompts 2))
        (should (looking-at "\\[y\\]"))
        (my-notes-backlinks)
        (should (= prompts 2))))))

(ert-deftest my-notes-native-markdown-fallback ()
  (my-notes-test--project
    (find-file (my-notes-test--write "from.md" ""))
    (dolist (url '("https://example.com/test.md" "//example.com/test.md"
                   "picture.jpg" "file:/tmp/note.md" "mailto:team@example.com"))
      (should-not (my-notes--follow-link url)))
    (should-not (car xref--history))))

(ert-deftest my-notes-collect-headings-filters-and-disambiguates ()
  (my-notes-test--project
    (let ((api (my-notes-test--write
                "docs/api.md"
                (concat "<!--\n# Commented\n-->\n"
                        "# API Guide ###\n\n"
                        "```sh\n# shell comment\n```\n\n"
                        "~~~\n## fenced\n~~~\n\n"
                        "    ## indented\n\n"
                        "## Configuration\n\n"
                        "## Configuration ##\n")))
          (_cli (my-notes-test--write
                 "docs/cli.md"
                 "# CLI Reference\n\n## Configuration\n"))
          (plain (my-notes-test--write "plain.md" "## Standalone\n")))
      (let ((labels (mapcar (lambda (c) (substring-no-properties (car c)))
                            (my-notes--collect-headings root))))
        (should (equal labels
                       '("# API Guide  docs/api.md:4"
                         "## Configuration  API Guide  docs/api.md:16"
                         "## Configuration  API Guide  docs/api.md:18"
                         "# CLI Reference  docs/cli.md:1"
                         "## Configuration  CLI Reference  docs/cli.md:3"
                         "## Standalone  plain.md:1"))))
      ;; Live unsaved buffer edits (even when narrowed) are reflected immediately.
      (find-file plain)
      (goto-char (point-max))
      (insert "\n### Unsaved Section\n")
      (narrow-to-region (point-min) (line-end-position 1))
      (let ((labels (mapcar (lambda (c) (substring-no-properties (car c)))
                            (my-notes--collect-headings root))))
        (should (member "### Unsaved Section  plain.md:3" labels)))
      (widen)
      (should (equal (mapcar #'my-notes--heading-text (my-notes--file-headings api))
                     '("API Guide" "Configuration" "Configuration"))))))

(ert-deftest my-notes-find-heading-jump-and-history ()
  (my-notes-test--project
    (let ((empty-prompts 0))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (cl-incf empty-prompts) "")))
        (my-notes-find-heading)
        (should (= empty-prompts 0))))
    (let* ((source (my-notes-test--write "index.md" "# Home\n\nIntro\n"))
           (target (my-notes-test--write
                    "docs/api.md"
                    "# API Guide\n\n## Auth\n\n## Configuration\n"))
           (choice "## Configuration  API Guide  docs/api.md:5"))
      (find-file source)
      (goto-char (point-max))
      (let ((start-pos (point)))
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) choice)))
          (my-notes-find-heading)
          (should (equal buffer-file-name target))
          (should (= (line-number-at-pos) 5))
          (should (looking-at "## Configuration"))
          ;; Jumping to the exact current position does not push a redundant entry.
          (my-notes-find-heading)
          (xref-go-back)
          (should (equal buffer-file-name source))
          (should (= (point) start-pos))
          (should-not (car xref--history)))))))

(defun my-notes-test--link-heading (choice &optional prefix)
  "Select CHOICE through Consult, optionally using the PREFIX shortcut."
  (cl-letf (((symbol-function 'completing-read)
             (lambda (prompt table _pred require-match &rest _)
               (should (equal prompt "Link to heading: "))
               (should require-match)
               (should (test-completion choice table))
               choice)))
    (if prefix
        (let ((current-prefix-arg '(4))) (call-interactively #'my-notes-insert-link))
      (call-interactively #'my-notes-insert-heading-link))))

(ert-deftest my-notes-heading-link-round-trip ()
  (my-notes-test--project
    (let* ((markdown-hide-urls t)
           (source (my-notes-test--write "home.md" ""))
           (target (my-notes-test--write "docs/api.md" "# API Guide\n\n## Rules\n\nBody\n")))
      (find-file target)
      (goto-char (point-max))
      (find-file source)
      (dolist (example '(("# API Guide  docs/api.md:1" "[API Guide](docs/api.md#api-guide)" 1)
                         ("## Rules  API Guide  docs/api.md:3" "[API Guide # Rules](docs/api.md#rules)" 3)))
        (erase-buffer)
        (my-notes-test--link-heading (car example))
        (should (equal (buffer-string) (cadr example)))
        (should-not (car xref--history))
        (font-lock-ensure)
        (goto-char 2)
        (markdown-follow-thing-at-point nil)
        (should (equal buffer-file-name target))
        (should (= (line-number-at-pos) (nth 2 example)))
        (xref-go-back)
        (should (equal buffer-file-name source))
        (should (= (point) 2))
        (should-not (car xref--history))))))

(ert-deftest my-notes-heading-link-labels-and-prefix ()
  (my-notes-test--project
    (my-notes-test--write "guide.md" "## Preamble\n# Part One\n# Appendix\n## Part One\n")
    (my-notes-test--write "plain-note.md" "## Rules\n")
    (find-file (my-notes-test--write "home.md" "custom"))
    (let ((transient-mark-mode t))
      (push-mark (point-max) t t)
      (my-notes-test--link-heading "## Rules  plain-note.md:1" t)
      (should (equal (buffer-string) "[custom](plain-note.md#rules)"))
      (deactivate-mark))
    (dolist (example '(("## Preamble  Part One  guide.md:1" "[Part One # Preamble](guide.md#preamble)")
                       ("# Part One  guide.md:2" "[Part One](guide.md#part-one)")
                       ("# Appendix  Part One  guide.md:3" "[Part One # Appendix](guide.md#appendix)")
                       ("## Part One  Part One  guide.md:4" "[Part One](guide.md#part-one-1)")
                       ("## Rules  plain-note.md:1" "[Plain Note # Rules](plain-note.md#rules)")))
      (erase-buffer)
      (my-notes-test--link-heading (car example))
      (should (equal (buffer-string) (cadr example))))
    (let ((my-notes-heading-link-separator " § "))
      (erase-buffer)
      (my-notes-test--link-heading "## Rules  plain-note.md:1")
      (should (equal (buffer-string) "[Plain Note § Rules](plain-note.md#rules)")))))

(ert-deftest my-notes-heading-link-same-file-unsaved-and-narrowed ()
  (my-notes-test--project
    (find-file (my-notes-test--write "home.md" "# Home\n## Rules\n"))
    (goto-char (point-max))
    (insert "## Rules\n\n")
    (let ((second (save-excursion (forward-line -2) (point))))
      (narrow-to-region second (point-max))
      (my-notes-test--link-heading "## Rules  Home  home.md:3")
      (should (equal (buffer-string) "## Rules\n\n[Rules](#rules-1)"))
      (search-backward "[Rules]")
      (markdown-follow-thing-at-point nil)
      (should (= (point) second))
      (should (buffer-narrowed-p))
      (xref-go-back)
      (should (looking-at "\\[Rules\\]"))
      (goto-char (point-max))
      (insert "\n")
      (my-notes-test--link-heading "## Rules  Home  home.md:2")
      (should (string-suffix-p "[Rules](#rules)" (buffer-string)))
      (search-backward "[Rules]")
      (markdown-follow-thing-at-point nil)
      (should-not (buffer-narrowed-p))
      (should (= (line-number-at-pos) 2))
      (goto-char (point-max))
      (insert "\n")
      (my-notes-test--link-heading "# Home  home.md:1")
      (should (string-suffix-p "[Home](#home)" (buffer-string))))))

(ert-deftest my-notes-heading-link-encoded-backlinks ()
  (my-notes-test--project
    (let ((target (my-notes-test--write "docs/Plan #1.md" "# My [API]\n## Café \\ Rules\n")))
      (find-file (my-notes-test--write "sub/home.md" ""))
      (my-notes-test--link-heading "## Café \\ Rules  My [API]  docs/Plan #1.md:2")
      (should (equal (buffer-string)
                     "[My \\[API\\] # Café \\\\ Rules](../docs/Plan%20%231.md#café--rules)"))
      (save-buffer)
      (should (= (length (my-notes--collect-backlinks root target)) 1))
      (goto-char 2)
      (markdown-follow-thing-at-point nil)
      (should (equal buffer-file-name target))
      (should (= (line-number-at-pos) 2)))))

(ert-deftest my-notes-heading-link-invalid-targets ()
  (with-temp-buffer
    (should-error (my-notes-insert-heading-link) :type 'user-error))
  (my-notes-test--project
    (find-file (my-notes-test--write "home.md" "keep"))
    (let ((transient-mark-mode t))
      (push-mark (point-max) t t)
      (my-notes-insert-heading-link)
      (my-notes-test--write "empty.md" "# ???\n## ???\n")
      (dolist (choice '("# ???  empty.md:1" "## ???  ???  empty.md:2"))
        (should-error (my-notes-test--link-heading choice) :type 'user-error))
      (should (equal (buffer-string) "keep"))
      (should-not (buffer-modified-p))
      (should-not (car xref--history)))))

(ert-deftest my-notes-heading-link-literal-numeric-suffixes ()
  (my-notes-test--project
    (let ((target (my-notes-test--write
                   "rules.md" "# Rules\n## Rules-1\n## Rules\n## Rules-1\n")))
      (find-file (my-notes-test--write "index.md" ""))
      (dolist (example '(("## Rules-1  Rules  rules.md:2" "rules-1" 2)
                         ("## Rules  Rules  rules.md:3" "rules-2" 3)
                         ("## Rules-1  Rules  rules.md:4" "rules-1-1" 4)))
        (erase-buffer)
        (my-notes-test--link-heading (car example))
        (should (string-suffix-p (concat "(rules.md#" (cadr example) ")") (buffer-string)))
        (goto-char 2)
        (markdown-follow-thing-at-point nil)
        (should (equal buffer-file-name target))
        (should (= (line-number-at-pos) (nth 2 example)))
        (xref-go-back)))))

(ert-deftest my-notes-anchor-normalized-aliases-and-collisions ()
  (with-temp-buffer
    (insert "# Foo_bar\n## Foo_bar\n## A & B\n## Trailing-\n## ___\n")
    (dolist (example '(("foobar" 1) ("foobar-1" 2) ("a-b" 3) ("trailing" 4)))
      (should (my-notes--goto-anchor (car example)))
      (should (= (line-number-at-pos) (cadr example))))
    (should-not (my-notes--goto-anchor "--"))
    (goto-char (point-max))
    (insert "## Foobar\n## A B\n")
    ;; An exact match anywhere in the file wins over an earlier alias.
    (should (my-notes--goto-anchor "FOOBAR"))
    (should (= (line-number-at-pos) 6))
    (should (my-notes--goto-anchor "a-b"))
    (should (= (line-number-at-pos) 7))
    (let ((start (point)) report)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (setq report (apply #'format fmt args)))))
        (should-not (my-notes--goto-anchor "foo_bar_"))
        (should (string-match-p "Ambiguous" report)))
      (should (= (point) start)))))

(ert-deftest my-notes-heading-link-cancel-preview ()
  (my-notes-test--project
    (let* ((transient-mark-mode t)
           (source (my-notes-test--write "home.md" "# Home\nselected"))
           (original (find-file source)))
      (goto-char (point-max))
      (push-mark (line-beginning-position) t t)
      ;; Exercise Consult's actual xref preview and cleanup on cancellation.
      (cl-letf (((symbol-function 'consult--read)
                 (lambda (choices &rest options)
                   (let ((state (plist-get options :state)))
                     (funcall state 'setup nil)
                     (funcall state 'preview (cdar choices))
                     (should (looking-at "# Home"))
                     (funcall state 'preview nil)
                     (funcall state 'exit nil)
                     (funcall state 'return nil)
                     (signal 'quit nil)))))
        (should (eq 'cancelled
                    (condition-case nil (my-notes-insert-heading-link)
                      (quit 'cancelled)))))
      (should (eq original (current-buffer)))
      (should (= (point) (point-max)))
      (should (use-region-p))
      (should (= (mark) (line-beginning-position)))
      (should (equal (buffer-string) "# Home\nselected"))
      (should-not (buffer-modified-p))
      (should-not (car xref--history)))))

(ert-deftest my-notes-yaml-frontmatter-unsaved-and-readonly ()
  (my-notes-test--project
    ;; 1. Leading YAML frontmatter `# comments' are ignored and line numbers stay exact.
    (let ((fm (my-notes-test--write
               "fm.md"
               "---\n# comment\ntitle: Example\n---\n\n# Actual Title\n## Section\n")))
      (should (equal (my-notes--heading-title fm) "Actual Title"))
      (let ((hs (my-notes--file-headings fm)))
        (should (equal (mapcar #'my-notes--heading-text hs) '("Actual Title" "Section")))
        (should (equal (mapcar #'my-notes--heading-line hs) '(6 7)))))
    ;; 2. Encoding a heading link to an unsaved buffer on disk uses `#anchor'.
    (let ((unsaved (expand-file-name "docs/brand-new.md" root)))
      (should-not (file-exists-p unsaved))
      (should (equal (my-notes--encode-link-target unsaved unsaved "intro") "#intro")))
    ;; 3. Read-only buffer aborts before creating an orphan stub file on disk.
    (let ((ro (my-notes-test--write "ro.md" "locked"))
          (stub-created nil))
      (find-file ro)
      (read-only-mode 1)
      (cl-letf (((symbol-function 'my-notes--read-note)
                 (lambda (&rest _) '(new . "Orphan Note")))
                ((symbol-function 'my-notes--create-stub)
                 (lambda (&rest _) (setq stub-created t))))
        (should-error (my-notes-insert-link) :type 'buffer-read-only))
      (should-not stub-created)
      (should-not (file-exists-p (expand-file-name "docs/orphan-note.md" root))))))

(ert-deftest my-notes-follow-symlink-same-file-and-lazy-backlinks ()
  (my-notes-test--project
    ;; 1. Following a symlinked same-file anchor jumps in-buffer without `find-file'.
    (let* ((file (my-notes-test--write "target.md" "# Top\n\n[jump](alias.md#sec)\n\n## Sec\n"))
           (alias (expand-file-name "alias.md" root))
           (find-file-calls 0))
      (make-symbolic-link file alias)
      (find-file file)
      (search-forward "[jump]")
      (goto-char (+ (match-beginning 0) 2))
      (cl-letf (((symbol-function 'find-file)
                 (lambda (&rest _) (cl-incf find-file-calls))))
        (should (my-notes--follow-link "alias.md#sec")))
      (should (= find-file-calls 0))
      (should (looking-at "## Sec")))
    ;; 2. `my-notes--backlinks-in-file' skips Markdown parsing when no link targets TARGET.
    (let ((target (my-notes-test--write "dest.md" "# Dest\n"))
          (unrelated (my-notes-test--write "other.md" "[x](somewhere-else.md)\n"))
          (prepares 0))
      (cl-letf (((symbol-function 'my-notes--prepare-markdown)
                 (let ((orig (symbol-function 'my-notes--prepare-markdown)))
                   (lambda ()
                     (cl-incf prepares)
                     (funcall orig)))))
        (should-not (my-notes--backlinks-in-file root unrelated target))
        (should (= prepares 0))))))

(ert-deftest my-notes-rg-preserves-buffer-local-env ()
  "`my-notes--rg' preserves buffer-local `exec-path' and `process-environment' inside `with-temp-buffer'."
  (my-notes-test--project
    (let (seen-exec-path seen-env)
      (with-temp-buffer
        (setq-local exec-path (cons "/nix/store/fake-rg/bin" exec-path))
        (setq-local process-environment (cons "MY_NOTES_TEST_ENV=project" process-environment))
        (cl-letf (((symbol-function 'process-file)
                   (lambda (&rest _)
                     (setq seen-exec-path exec-path
                           seen-env (getenv "MY_NOTES_TEST_ENV"))
                     (insert "./a.md\0")
                     0)))
          (should (equal (my-notes--rg root "--files") '("./a.md")))))
      (should (equal (car seen-exec-path) "/nix/store/fake-rg/bin"))
      (should (equal seen-env "project")))))

;;; my-notes-test.el ends here
