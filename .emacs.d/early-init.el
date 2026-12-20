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
(setq package-enable-at-startup nil)

;; Temporarily raise GC threshold and inhibit file-name handlers during startup.
(defvar my/default-file-name-handler-alist file-name-handler-alist)
(setq gc-cons-threshold most-positive-fixnum
      gc-cons-percentage 0.6
      file-name-handler-alist nil)

;; Restore `file-name-handler-alist' before `my/home-on-startup' (which uses
;; `file-remote-p'), and restore GC settings once startup completes.
(add-hook 'emacs-startup-hook
          (lambda ()
            (setq file-name-handler-alist
                  (delete-dups (append file-name-handler-alist
                                       my/default-file-name-handler-alist))))
          -90)

(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold (* 32 1024 1024)
                  gc-cons-percentage 0.1))
          99)

;; Disable frame chrome before initial GUI frame creation to avoid resize churn.
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(menu-bar-lines . 0) default-frame-alist)
(setq tool-bar-mode nil
      menu-bar-mode nil)

;; Resizing the Emacs frame can be a terribly expensive part of changing the
;; font. By inhibiting this, we easily halve startup times with fonts that are
;; larger than the system default.
(setq frame-inhibit-implied-resize t)

(setq inhibit-compacting-font-caches t)

(when (boundp 'read-process-output-max)
  ;; 1MB in bytes, default 4096 bytes
  (setq read-process-output-max 1048576))

(provide 'early-init)
