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

;; Resizing the Emacs frame can be a terribly expensive part of changing the
;; font. By inhibiting this, we easily halve startup times with fonts that are
;; larger than the system default.
(setq frame-inhibit-implied-resize t)

(setq inhibit-compacting-font-caches t)

(when (boundp 'read-process-output-max)
  ;; 1MB in bytes, default 4096 bytes
  (setq read-process-output-max 1048576))

(provide 'early-init)
