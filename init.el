;;; init.el --- Initialize Emacs from readme.org  -*- lexical-binding: t -*-

;;; Commentary:
;; The configuration lives in readme.org and is tangled to config.el.
;; config.el is regenerated whenever readme.org is newer.

;;; Code:

(defconst config-org (locate-user-emacs-file "readme.org"))
(defconst config-el (locate-user-emacs-file "config.el"))
(defconst config-email-el (locate-user-emacs-file "local/email.el"))

(when (or (not (file-exists-p config-el))
          (file-newer-than-file-p config-org config-el))
  (require 'org)
  (require 'ob-tangle)
  ;; readme.org has an `eval' local variable (tangle on save): don't let its
  ;; safety prompt block startup.
  (let ((enable-local-variables :safe))
    (org-babel-tangle-file config-org config-el "emacs-lisp")))

(load config-el nil 'nomessage)

(when (file-exists-p config-email-el)
  (load config-email-el nil 'nomessage))

(provide 'init)
;;; init.el ends here
