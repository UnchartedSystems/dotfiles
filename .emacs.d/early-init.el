;;; -*- lexical-binding: t; -*-

;;; Fixes native-comp error for MacPorts Emacs.app
(when (eq system-type 'darwin)
  (let* ((dir-p (lambda (p) (and p (file-directory-p p) p)))
         (latest-dir
          (lambda (pattern)
            (car (sort (delq nil (mapcar dir-p (file-expand-wildcards pattern)))
                       (lambda (a b) (string-version-lessp b a))))))
         (gcc-dir (funcall latest-dir "/opt/local/lib/gcc[0-9]*"))
         (arch-dir (and gcc-dir
                        (funcall latest-dir (expand-file-name "gcc/*/*" gcc-dir))))
         (existing (delq nil (mapcar dir-p (list gcc-dir
                                                 "/opt/local/lib/libgcc"
                                                 arch-dir))))
         (current (getenv "LIBRARY_PATH")))
    (when existing
      (setenv "LIBRARY_PATH"
              (mapconcat #'identity
                         (if (and current (not (equal current "")))
                             (append existing (list current))
                           existing)
                         ":")))))

;; Example Elpaca early-init.el -*- lexical-binding: t; -*-
(setq package-enable-at-startup nil
      load-prefer-newer t)

;; Temporarily raise GC threshold during startup, keeping a bounded ceiling.
;; Leave `gc-cons-percentage' at 0.1 so `ultra-scroll-mode' (initialized on
;; `after-init-hook') snapshots the real post-startup value.
(setq gc-cons-threshold (* 128 1024 1024)
      gc-cons-percentage 0.1)

(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold (* 32 1024 1024)))
          99)

;; Disable frame chrome before initial GUI frame creation to avoid resize churn.
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(menu-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars) default-frame-alist)
(setq tool-bar-mode nil
      menu-bar-mode nil)
(when (boundp 'scroll-bar-mode)
  (setq scroll-bar-mode nil))

;; Resizing the Emacs frame can be a terribly expensive part of changing the
;; font. By inhibiting this, we easily halve startup times with fonts that are
;; larger than the system default.
(setq frame-inhibit-implied-resize t)

(setq inhibit-compacting-font-caches t)

;; 1 MiB in bytes (Emacs 31 default is 64 KiB).
(setq read-process-output-max (* 1024 1024))

(provide 'early-init)
