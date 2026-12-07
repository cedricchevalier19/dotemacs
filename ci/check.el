;;; check.el --- Check a started configuration  -*- lexical-binding: t -*-

;;; Commentary:

;; Loaded after init.el in batch mode (see .github/workflows/emacs-versions.yml):
;;
;;   emacs --batch --init-directory . -l early-init.el -l init.el -l ci/check.el
;;
;; Batch mode runs neither `after-init-hook' nor `emacs-startup-hook': run
;; them, then check that the main modes are on and the main packages load.
;; Exits with status 1 when something is wrong.

;;; Code:

(run-hooks 'after-init-hook 'emacs-startup-hook)

(defvar check-failures nil
  "What went wrong, most recent first.")

(dolist (mode '(which-key-mode vertico-mode marginalia-mode global-corfu-mode
                savehist-mode repeat-mode delete-selection-mode
                global-auto-revert-mode save-place-mode global-hl-todo-mode
                smartparens-global-mode))
  (unless (and (boundp mode) (symbol-value mode))
    (push (format "%s is off" mode) check-failures)))

(dolist (feature '(org org-agenda magit magit-todos eglot consult embark
                   markdown-mode avy wgrep citar-typst))
  (condition-case err
      (require feature)
    (error (push (format "cannot load %s: %s" feature (error-message-string err))
                 check-failures))))

(dolist (key '(("M-o" . other-window)
               ("C-:" . avy-goto-char-timer)
               ("C-x b" . consult-buffer)
               ("C-x g" . magit-status)))
  (unless (eq (keymap-lookup global-map (car key)) (cdr key))
    (push (format "%s is not bound to %s" (car key) (cdr key)) check-failures)))

(with-temp-buffer
  (setq buffer-file-name (expand-file-name "ROADMAP.md" temporary-file-directory))
  (set-auto-mode)
  (unless (eq major-mode 'gfm-mode)
    (push (format "a .md file opens in %s, not gfm-mode" major-mode)
          check-failures))
  (set-buffer-modified-p nil))

(if (null check-failures)
    (message "Configuration check passed on Emacs %s (Org %s)"
             emacs-version (org-version))
  (dolist (failure (reverse check-failures))
    (message "FAIL: %s" failure))
  (kill-emacs 1))

;;; check.el ends here
