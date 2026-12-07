;;; early-init.el --- Early startup settings  -*- lexical-binding: t -*-

;;; Commentary:
;; Loaded before the package system and the first frame are initialized.

;;; Code:

;; Defer garbage collection during startup, then restore a sane threshold
;; (a permanently huge threshold makes each GC pause long).
(setq gc-cons-threshold most-positive-fixnum
      gc-cons-percentage 0.6)

;; Skip file-name handlers (tramp, compression, ...) while loading init files.
(defvar my--file-name-handler-alist file-name-handler-alist)
(setq file-name-handler-alist nil)

(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold (* 32 1024 1024)
                  gc-cons-percentage 0.1
                  file-name-handler-alist
                  (delete-dups (append file-name-handler-alist
                                       my--file-name-handler-alist)))))

;; Packages are initialized explicitly in config.el.
(setq package-enable-at-startup nil)

;; Prefer newer source over stale byte-code.
(setq load-prefer-newer t)

;; Third-party packages emit compiler warnings (e.g. indent-tools refers to
;; helm-imenu and undo-tree-undo) when natively compiled on first load:
;; log them in *Warnings* without popping that buffer up.
(setq native-comp-async-report-warnings-errors 'silent)

;; Larger reads from subprocesses (LSP servers send big JSON payloads).
(setq read-process-output-max (* 1024 1024))

;; An Emacs built without graphics has no tool bar or scroll bars.
(dolist (mode '(menu-bar-mode tool-bar-mode scroll-bar-mode))
  (when (fboundp mode)
    (funcall mode -1)))

;; Do not resize the frame at this early stage.
(setq frame-inhibit-implied-resize t)

;;; early-init.el ends here
