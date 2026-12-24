;;; my-markdown-fill-test.el --- Markdown window layout tests -*- lexical-binding: t; -*-

;; From ~/.emacs.d:
;; emacs -Q --batch -L lisp -L elpaca/builds/visual-fill-column \
;;   -L elpaca/builds/markdown-mode -L elpaca/builds/markdown-table-wrap \
;;   -l test/my-markdown-fill-test.el \
;;   -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'markdown-mode)
(require 'my-markdown-fill)

(defmacro my-markdown-fill-test--with-window (mode &rest body)
  "Run BODY with MODE displayed in a single batch Emacs window."
  (declare (indent 1))
  `(let ((markdown-mode-hook '(my/markdown-visual-fill))
         (visual-fill-column-width 66)
         (visual-fill-column-center-text t)
         (original-width (window-total-width)))
     (with-temp-buffer
       (save-window-excursion
         (delete-other-windows)
         (switch-to-buffer (current-buffer))
         (unwind-protect
             (progn (,mode) ,@body)
           (set-frame-width nil original-width))))))

(ert-deftest my-markdown-fill-resize ()
  (my-markdown-fill-test--with-window markdown-mode
    (should visual-fill-column-mode)
    (should visual-fill-column-fringes-outside-margins)
    (dolist (case '((100 17 17 66) (80 7 7 66) (71 2 3 66) (70 2 2 66)
                    (69 2 2 65) (68 2 2 64) (67 2 2 63) (66 2 2 62)
                    (60 2 2 56) (40 2 2 36) (81 7 8 66)))
      (pcase-let ((`(,width ,left ,right ,body) case))
        (set-frame-width nil width)
        (visual-fill-column-adjust)
        (should (equal (window-margins) (cons left right)))
        (should (= (window-width) body))))))

(ert-deftest my-markdown-fill-tiny-splits ()
  (my-markdown-fill-test--with-window markdown-mode
    ;; The left window also reserves one column for the terminal divider.
    (let ((window-min-width 2))
      (dolist (case '((4 nil) (5 1 . 1) (6 1 . 1) (7 2 . 2)))
        (let ((other (split-window-right (car case))))
          (visual-fill-column-adjust)
          (should (equal (window-margins) (cdr case)))
          (should (>= (window-width) (window-safe-min-size nil t)))
          (delete-window other))))))

(ert-deftest my-markdown-fill-gfm-zoom-and-disable ()
  (my-markdown-fill-test--with-window gfm-mode
    (set-frame-width nil 120)
    (let ((other (split-window-right 40)))
      (dolist (scale '(1 -1 0))
        ;; Force both windows to depend on the text-scale hook for refresh.
        (set-window-margins nil nil)
        (set-window-margins other nil)
        (text-scale-set scale)
        (should (equal (window-margins) '(2 . 2)))
        (should (equal (window-margins other) '(7 . 7))))
      (visual-fill-column-mode -1)
      (dolist (win (list (selected-window) other))
        (should (equal (window-margins win) '(nil . nil)))
        (should-not (window-parameter win 'min-margins))))))

(ert-deftest my-markdown-fill-padding-stays-at-top ()
  (my-markdown-fill-test--with-window gfm-mode
    (let* ((padding my/markdown--padding)
           (top (overlay-get padding 'before-string)))
      (should (equal top "\n"))
      (should (eq 'default (get-text-property 0 'face top)))
      (should-not (overlay-get padding 'after-string))
      (dolist (text '("No final newline" "Final newline\n" ""))
        (erase-buffer)
        (insert text)
        (should (= (overlay-start padding) (point-min)))
        (should (= (overlay-end padding) (point-min)))
        (goto-char (point-min))
        (insert "Start ")
        (goto-char (point-max))
        (insert "End")
        (should (= (overlay-start padding) (point-min)))
        (should (= (overlay-end padding) (point-min)))
        (should (equal (buffer-string) (concat "Start " text "End")))))))

(ert-deftest my-markdown-fill-padding-lifecycle ()
  (my-markdown-fill-test--with-window markdown-mode
    (insert "First\nMiddle\nLast")
    (set-buffer-modified-p nil)
    (let ((first my/markdown--padding))
      (visual-fill-column-mode -1)
      (should-not (overlay-buffer first))
      (should-not my/markdown--padding))
    (save-restriction
      (narrow-to-region 7 13)
      (visual-fill-column-mode 1)
      (should (buffer-narrowed-p)))
    (should (= (overlay-start my/markdown--padding) (point-min)))
    (should (= (overlay-end my/markdown--padding) (point-min)))
    (let ((previous my/markdown--padding))
      (my/markdown-visual-fill)
      (should-not (overlay-buffer previous)))
    (should-not (buffer-modified-p))
    (should (equal (buffer-string) "First\nMiddle\nLast"))
    (let ((last my/markdown--padding))
      (text-mode)
      (should-not (overlay-buffer last))
      (should-not my/markdown--padding))))

(ert-deftest my-markdown-fill-buffer-switch ()
  (my-markdown-fill-test--with-window markdown-mode
    (set-frame-width nil 60)
    (visual-fill-column-adjust)
    (should (equal (window-margins) '(2 . 2)))
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (text-mode)
      (should (equal (window-margins) '(nil . nil)))
      (visual-fill-column-mode 1)
      (should (equal (window-margins) '(nil . nil))))))

(ert-deftest my-markdown-wide-round-trip ()
  (my-markdown-fill-test--with-window gfm-mode
    (visual-line-mode 1)
    (set-frame-width nil 160)
    (let ((other (split-window-right 80)))
      (my/markdown-wide-mode 1)
      (my/markdown-wide-mode 1) ; Re-enabling must preserve the saved layout.
      (should truncate-lines)
      (should-not visual-line-mode)
      (should-not visual-fill-column-mode)
      (should-not my/markdown--padding)
      (dolist (window (list (selected-window) other))
        (should (equal (window-margins window) '(nil . nil)))
        (set-window-hscroll window 10))
      (my/markdown-wide-mode -1)
      (should visual-line-mode)
      (should visual-fill-column-mode)
      (should my/markdown--padding)
      (should-not truncate-lines)
      (dolist (window (list (selected-window) other))
        (should (= 66 (window-width window)))
        (should (zerop (window-hscroll window)))))))

(ert-deftest my-markdown-wide-preserves-manual-settings ()
  (my-markdown-fill-test--with-window markdown-mode
    (visual-fill-column-mode -1)
    (visual-line-mode -1)
    (dolist (truncate '(nil t))
      (setq-local truncate-lines truncate)
      (my/markdown-wide-mode 1)
      (should truncate-lines)
      (my/markdown-wide-mode -1)
      (should (eq truncate-lines truncate))
      (should-not visual-line-mode)
      (should-not visual-fill-column-mode))))

(ert-deftest my-markdown-table-display-and-source ()
  (skip-unless (locate-library "markdown-table-wrap-pretty"))
  (my-markdown-fill-test--with-window gfm-mode
    (visual-line-mode 1)
    (setq-local markdown-hide-urls t)
    (set-frame-width nil 110)
    (visual-fill-column-adjust)
    (insert "| Name | Description |\n| --- | --- |\n"
            "| A | This long description should wrap inside its own cell even in a wide window with centered text. |\n"
            "| B | [link](https://example.org) |\n")
    (goto-char (point-min))
    (forward-line 2)
    (forward-char 2)
    (font-lock-ensure)
    (set-buffer-modified-p nil)
    (let ((source (buffer-string)))
      (my/markdown-toggle-table)
      (let* ((display (get-char-property (point) 'display))
             (lines (split-string display "\n" t)))
        (should (> (length lines) 1))
        (dolist (line lines)
          (should (<= (string-width line) (window-width)))))
      (my/markdown-toggle-table)
      (should-not (get-char-property (point) 'display))
      (my/markdown-toggle-table)
      (my/markdown-wide-mode 1)
      (should-not (get-char-property (point) 'display))
      (my/markdown-wide-mode -1)
      (should (equal source (buffer-string)))
      (should-not (buffer-modified-p))
      (my/markdown-toggle-table)
      (insert "x")
      (should-not (get-char-property (point) 'display)))))

;;; my-markdown-fill-test.el ends here
