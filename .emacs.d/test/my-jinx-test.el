;;; my-jinx-test.el --- Regression tests for lisp/my-jinx.el -*- lexical-binding: t; -*-

;; From ~/.emacs.d:
;; emacs -Q --batch \
;;   --eval '(dolist (d (directory-files "elpaca/builds" t "^[^.]")) (add-to-list (quote load-path) d))' \
;;   -L lisp -l test/my-jinx-test.el -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'cl-lib)
(require 'jinx)
(require 'my-jinx)

(my/jinx-setup)

(defmacro my-jinx-test--with-dict (initial &rest body)
  "Run BODY with `my/jinx-dictionary-file' bound to a temp file containing INITIAL."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "my-jinx-test-" t))
          (file (expand-file-name "dictionary.txt" dir))
          (my/jinx-dictionary-file file)
          (my/jinx--dictionary-table nil)
          (my/jinx--dictionary-loaded-file nil))
     (unwind-protect
         (progn
           (when ,initial
             (let ((coding-system-for-write 'utf-8-unix))
               (with-temp-file file (insert ,initial))))
           (my/jinx--reload)
           ,@body)
       (dolist (buf (my/jinx--visiting-buffers file))
         (when (buffer-live-p buf)
           (with-current-buffer buf (set-buffer-modified-p nil))
           (kill-buffer buf)))
       (delete-directory dir t))))

(defun my-jinx-test--slurp (file)
  "Read FILE as UTF-8 string."
  (let ((coding-system-for-read 'utf-8-unix))
    (with-temp-buffer
      (insert-file-contents file)
      (buffer-string))))

(ert-deftest my-jinx-add-sort-dedup-and-comments ()
  (my-jinx-test--with-dict "# Personal dictionary\nzeta\n"
    (should (my/jinx--add-word "alpha"))
    (should-not (my/jinx--add-word "alpha"))
    (should (my/jinx--add-word "'quoted'"))
    (should (my/jinx--add-word "O’Reilly"))
    (should (my/jinx--add-word "don't"))
    (should (equal (my-jinx-test--slurp file)
                   "# Personal dictionary\nO’Reilly\nalpha\ndon't\nquoted\nzeta\n"))))

(ert-deftest my-jinx-rejects-invalid-words ()
  (my-jinx-test--with-dict nil
    (dolist (bad '("" "   " "''" "#comment" "two words" "line\nbreak" "foo-bar" "foo!"))
      (should-error (my/jinx--add-word bad) :type 'user-error))
    (should-not (file-exists-p file))))

(ert-deftest my-jinx-word-extraction-and-meow-selection ()
  (with-temp-buffer
    (insert "hello   'quoted' O’Reilly don't foo-bar")
    ;; On ordinary word
    (goto-char 2)
    (should (equal (my/jinx--word-at-point) "hello"))
    ;; On whitespace between words: must not jump backward
    (goto-char 7)
    (should-not (my/jinx--word-at-point))
    ;; Inside quoted word: strips outer quotes
    (goto-char 12)
    (should (equal (my/jinx--word-at-point) "quoted"))
    ;; On apostrophe-joined word without selection
    (goto-char 20)
    (should (equal (my/jinx--word-at-point) "O’Reilly"))
    ;; Partial Meow-style selection on `Reilly` inside `O’Reilly` expands
    (let ((transient-mark-mode t))
      (goto-char 20)
      (push-mark 26 t t)
      (should (equal (my/jinx--word-at-point) "O’Reilly"))
      ;; Partial selection inside `hello` (not apostrophe-split) stays exact
      (goto-char 1)
      (push-mark 5 t t)
      (should (equal (my/jinx--word-at-point) "hell"))
      ;; On hyphenated word `foo-bar`, word at point is just `foo`
      (deactivate-mark)
      (goto-char 34)
      (should (equal (my/jinx--word-at-point) "foo")))))

(ert-deftest my-jinx-validation-and-capitalization ()
  (my-jinx-test--with-dict "clojure\nMacOS\nO’Reilly\n"
    (with-temp-buffer
      (let ((jinx--dicts nil)
            (jinx--session-words nil))
        ;; Exact matches
        (should (eq (jinx--word-valid-p "clojure") t))
        (should (eq (jinx--word-valid-p "MacOS") t))
        (should (eq (jinx--word-valid-p "O’Reilly") t))
        ;; Capitalized form of lowercase dictionary word is accepted
        (should (eq (jinx--word-valid-p "Clojure") t))
        ;; ALL-CAPS and lowercase of mixed-case entry are not accepted
        (should-not (jinx--word-valid-p "CLOJURE"))
        (should-not (jinx--word-valid-p "macos"))
        (should-not (jinx--word-valid-p "o’reilly"))
        (should-not (jinx--word-valid-p "xyzzyunknown"))
        ;; Buffer-position signature used by `jinx--predicates' and `jinx--recheck-overlays'
        (insert "Clojure")
        (goto-char (point-max))
        (should (eq (jinx--word-valid-p (point-min)) t))))))

(ert-deftest my-jinx-save-keys-protocol-and-remove ()
  (my-jinx-test--with-dict nil
    (should (eq (alist-get ?@ jinx--save-keys) #'my/jinx--save-personal))
    (should (equal (my/jinx--save-personal 'format ?@ "foobaz")
                   '(("@" "foobaz" "Personal"))))
    (should-not (my/jinx--save-personal 'has ?@ "foobaz"))
    (my/jinx--save-personal 'add ?@ "foobaz")
    (should (eq (my/jinx--save-personal 'has ?@ "foobaz") t))
    (should-not (my/jinx--save-personal 'has ?@ "Foobaz"))
    (my/jinx--save-personal 'remove ?@ "foobaz")
    (should-not (my/jinx--save-personal 'has ?@ "foobaz"))
    (should (equal (my-jinx-test--slurp file) ""))))

(ert-deftest my-jinx-suggestions-return-fresh-strings ()
  (my-jinx-test--with-dict "foobaz\n"
    (let ((jinx--session-words '("foobaz" "foobar")))
      (let ((suggs (jinx--session-suggestions "foobax")))
        (should (member "foobaz" suggs))
        (should (member "foobar" suggs))
        (should (= 1 (cl-count "foobaz" suggs :test #'equal)))
        ;; Mutating text properties on returned suggestion must not taint hash keys
        (let ((cand (car (member "foobaz" suggs))))
          (put-text-property 0 (length cand) 'jinx--prefix "1 " cand))
        (maphash (lambda (k _)
                   (should-not (get-text-property 0 'jinx--prefix k)))
                 my/jinx--dictionary-table)))))

(ert-deftest my-jinx-multi-buffer-overlays-add-and-remove ()
  (my-jinx-test--with-dict nil
    (let ((buf1 (generate-new-buffer " *my-jinx-ov-1*"))
          (buf2 (generate-new-buffer " *my-jinx-ov-2*")))
      (unwind-protect
          (progn
            (dolist (buf (list buf1 buf2))
              (with-current-buffer buf
                (insert "xyzzyword otherbad")
                (setq-local jinx-mode t)
                (setq-local jinx--dicts nil)
                (setq-local jinx--session-words nil)
                (let ((ov1 (make-overlay 1 10))
                      (ov2 (make-overlay 11 19)))
                  (overlay-put ov1 'category 'jinx-overlay)
                  (overlay-put ov2 'category 'jinx-overlay))))
            ;; Adding `xyzzyword` clears its overlay in BOTH buffers while preserving `otherbad`
            (my/jinx--add-word "xyzzyword")
            (dolist (buf (list buf1 buf2))
              (with-current-buffer buf
                (let ((ovs (cl-remove-if-not
                            (lambda (ov) (eq (overlay-get ov 'category) 'jinx-overlay))
                            (overlays-in (point-min) (point-max)))))
                  (should (= (length ovs) 1))
                  (should (equal (buffer-substring (overlay-start (car ovs))
                                                   (overlay-end (car ovs)))
                                 "otherbad")))))
            ;; Removing calls `jinx--cleanup' across both buffers
            (let ((cleaned 0))
              (cl-letf (((symbol-function 'jinx--cleanup)
                         (lambda () (setq cleaned (1+ cleaned)))))
                (my/jinx--remove-word "xyzzyword")
                (should (= cleaned 2)))))
        (dolist (buf (list buf1 buf2))
          (when (buffer-live-p buf)
            (with-current-buffer buf (setq-local jinx-mode nil))
            (kill-buffer buf)))))))

(ert-deftest my-jinx-dirty-buffer-clean-revert-symlink-and-failed-write ()
  (my-jinx-test--with-dict "alpha\n"
    ;; 1. Dirty visiting buffer prevents mutation
    (let ((buf (find-file-noselect file)))
      (with-current-buffer buf
        (goto-char (point-max))
        (insert "unsaved\n")
        (should (buffer-modified-p)))
      (should-error (my/jinx--add-word "beta") :type 'user-error)
      (should-not (my/jinx--word-valid-p "beta"))
      ;; 2. Clean visiting buffer auto-reverts after mutation
      (with-current-buffer buf
        (revert-buffer t t t)
        (should-not (buffer-modified-p)))
      (should (my/jinx--add-word "beta"))
      (with-current-buffer buf
        (should (string-search "beta\n" (buffer-string))))
      ;; 3. Saving manual edits triggers `after-save-hook' reload
      (with-current-buffer buf
        (goto-char (point-max))
        (insert "gamma\n")
        (save-buffer))
      (should (eq (my/jinx--word-valid-p "gamma") t)))
    ;; 4. Symlink preservation on write
    (let* ((link (expand-file-name "dict-link.txt" dir))
           (my/jinx-dictionary-file link)
           (my/jinx--dictionary-table nil)
           (my/jinx--dictionary-loaded-file nil))
      (make-symbolic-link file link)
      (should (my/jinx--add-word "delta"))
      (should (file-symlink-p link))
      (should (string-search "delta\n" (my-jinx-test--slurp file))))
    ;; 5. Failed write keeps cache unchanged
    (cl-letf (((symbol-function 'my/jinx--write-file)
               (lambda (&rest _) (error "disk full"))))
      (should-error (my/jinx--add-word "epsilon"))
      (should-not (my/jinx--word-valid-p "epsilon")))))

(ert-deftest my-jinx-cold-start-after-jinx-load ()
  ;; Verify the exact `init.el' wiring: autoloads exist before `jinx' loads,
  ;; and loading `jinx' runs `my/jinx-setup' automatically.
  (let* ((emacs (expand-file-name invocation-name invocation-directory))
         (script
          "(progn
             (dolist (d (directory-files \"elpaca/builds\" t \"^[^.]\"))
               (add-to-list 'load-path d))
             (add-to-list 'load-path (expand-file-name \"lisp\"))
             (dolist (cmd '(my/jinx-add-word my/jinx-remove-word
                            my/jinx-open-dictionary my/jinx-reload-dictionary))
               (autoload cmd \"my-jinx\" nil t))
             (eval-after-load 'jinx '(progn (require 'my-jinx) (my/jinx-setup)))
             (unless (autoloadp (symbol-function 'my/jinx-add-word))
               (error \"expected autoload before jinx loads\"))
             (require 'jinx)
             (unless (and (featurep 'my-jinx)
                          (eq (alist-get ?@ jinx--save-keys) #'my/jinx--save-personal)
                          (advice-member-p #'my/jinx--word-valid-p #'jinx--word-valid-p))
               (error \"my/jinx-setup did not run on jinx load\")))")
         (status (call-process emacs nil nil nil "-Q" "--batch" "--eval" script)))
    (should (= status 0))))

(ert-deftest my-jinx-remote-guard-and-stamp-skip ()
  (my-jinx-test--with-dict "alpha\n"
    ;; Comparing a remote path to the local dictionary must not invoke TRAMP handlers.
    (let ((file-name-handler-alist
           (cons (cons "\\`/fake-remote:"
                       (lambda (op &rest args)
                         (if (eq op 'file-remote-p)
                             "/fake-remote:"
                           (error "Unexpected remote file op %S on %S" op args))))
                 file-name-handler-alist)))
      (should-not (my/jinx--same-file-p "/fake-remote:/tmp/foo.md" file)))
    ;; `my/jinx--on-jinx-mode' skips reloading when the file stamp is unchanged.
    (let ((reloads 0)
          (jinx-mode t))
      (cl-letf (((symbol-function 'my/jinx--read-file)
                 (let ((orig (symbol-function 'my/jinx--read-file)))
                   (lambda (f)
                     (setq reloads (1+ reloads))
                     (funcall orig f)))))
        (my/jinx--on-jinx-mode)
        (should (= reloads 0))
        ;; Modifying the file on disk triggers a reload on next activation.
        (let ((coding-system-for-write 'utf-8-unix))
          (with-temp-file file (insert "alpha\nbeta\n")))
        (my/jinx--on-jinx-mode)
        (should (= reloads 1))))))

(provide 'my-jinx-test)
;;; my-jinx-test.el ends here
