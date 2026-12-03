;;; init.el --- My Emacs configuration  -*- lexical-binding: t -*-

;;; Commentary:

;; It is inspired by:
;; - https://github.com/caiohcs/my-emacs/
;; - https://github.com/jchaffin/.emacs.d
;; - http://pragmaticemacs.com
;; - https://protesilaos.com/dotemacs
;; - https://vincent.demeester.fr/articles/my_organizational_workflow.html
;; - https://gitlab.com/howardabrams/spacemacs.d/blob/master/elisp/boxes.el
;; - http://doc.norang.ca/org-mode.html

;; Sections are outline headings (";;;" and deeper): use `outline-minor-mode'
;; to fold them and `consult-outline' or `consult-imenu' to jump between them.

;;; Code:

;;; Preconfiguration

;;;; Package management

(require 'package)
(add-to-list 'package-archives '("gnu"   . "https://elpa.gnu.org/packages/"))
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/"))
(package-initialize)

(unless (package-installed-p 'use-package)
  (package-refresh-contents)
  (package-install 'use-package))
(eval-and-compile
  (require 'use-package)
  (setq use-package-always-ensure t
        use-package-expand-minimally t))

(use-package bind-key)

;;;; Customization

;; Follow PARA method with org-roam:
;; - Project: Short-term efforts
;; - Area: Long-term responsibilities
;; - Resource: interests
;; - Archive: Inactive items

(defconst org-directory "~/org/"
  "org-mode directory, where most of the org-mode file lives")
(defconst org-roam-directory (expand-file-name "roam" org-directory)
  "Org-roam base directory")

(defconst org-projects-dir (expand-file-name "projects" org-roam-directory)
  "Primary tasks directory.")
(defconst org-inbox-file (expand-file-name "Inbox.org" org-roam-directory)
  "New stuff collected in this file.")
(defconst org-icalendar-file (expand-file-name "calendar.org" org-roam-directory)
  "Synchronize with office calendar")
(defconst org-people-file (expand-file-name "people.org" org-roam-directory)
  "org-contacts for colleagues")

(defconst org-home-dir (expand-file-name "home" org-roam-directory)
  "Home/personal roam directory")
(defconst org-home-projects-dir (expand-file-name "projects" org-home-dir)
  "Home projects directory")
(defconst org-friends-file (expand-file-name "friends.org" org-home-dir)
  "org-contacts for friends")

(defconst org-area-dir (expand-file-name "area" org-roam-directory)
  "Primary Area directory.")

(defconst org-references-dir (expand-file-name "references" org-roam-directory)
  "Primary Area directory.")
(defconst org-roam-bibfile (expand-file-name "zotero.bib" org-roam-directory)
  "Main bibfile")

(defconst org-archive-dir (expand-file-name "archive" org-roam-directory)
  "Directory of shareable, technical notes.")
(defconst org-completed-dir (expand-file-name "projects" org-archive-dir)
  "Directory of completed project files.")

;; External tools live in different places on macOS (Homebrew) and Linux.
(defun my/first-existing-file (&rest files)
  "Return the first of FILES that exists, or the first one if none does."
  (or (seq-find #'file-exists-p (mapcar #'expand-file-name files))
      (car files)))

(defconst my/plantuml-jar
  (my/first-existing-file "/usr/share/plantuml/plantuml.jar"
                          "/opt/homebrew/opt/plantuml/libexec/plantuml.jar"
                          "/usr/local/opt/plantuml/libexec/plantuml.jar")
  "PlantUML jar, used when there is no `plantuml' executable.")

;;; Generic

(use-package no-littering
  :demand t
  :commands (no-littering-expand-etc-file-name)
  :init
  (require 'recentf)

  (setq no-littering-etc-directory (expand-file-name "etc" user-emacs-directory))
  (setq no-littering-var-directory (expand-file-name "var" user-emacs-directory))
  ;; exclude from recentf
  (add-to-list 'recentf-exclude no-littering-var-directory)
  (add-to-list 'recentf-exclude no-littering-etc-directory)
  ;; store auto save files in the var directory.
  :config
  (setq auto-save-file-name-transforms
        `((".*" ,(no-littering-expand-var-file-name "auto-save/") t))))

;; `load-prefer-newer' is set in early-init.el.
;;;; auto compile
(use-package auto-compile
  :demand t
  :init
  (auto-compile-on-load-mode))

;; Hide noisy minor-mode lighters with the Emacs 31 built-in instead of the
;; `diminish' package: they are collapsed into a single indicator.
(setq mode-line-collapse-minor-modes
      '(smartparens-mode highlight-parentheses-mode olivetti-mode))

(setq custom-file (expand-file-name "local/custom.el" user-emacs-directory))
(load custom-file 'noerror 'nomessage)

;;; Programming

;;;; Formatting
(use-package apheleia
  :config
  ;; Python: sort imports and format with ruff instead of black.
  (dolist (mode '(python-mode python-ts-mode))
    (setf (alist-get mode apheleia-mode-alist) '(ruff-isort ruff)))
  (apheleia-global-mode +1))

(use-package clang-format
  :defer t)

;;;; Documentation
(use-package devdocs
  :bind (("C-h D" . devdocs-lookup))
  :hook
  (cmake-mode . (lambda () (setq-local devdocs-current-docs '("cmake~3.24"))))
  (sh-mode . (lambda () (setq-local devdocs-current-docs '("bash"))))
  )

;;;; Dumb-jump
;; https://github.com/jacktasia/dumb-jump

(use-package dumb-jump
  :defer t
  :custom
  (dumb-jump-force-searcher 'rg)
  :init
  ;; Append so that eglot (when active) is asked first.
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate 90))

;;;; CMake

;;;;; Edit
(use-package cmake-mode
  :mode ("CMakeLists\\.txt\\'" "\\.cmake\\'"))

(use-package cmake-font-lock
  :after (cmake-mode)
  :hook (cmake-mode . cmake-font-lock-activate))

;;;; Meson
(use-package meson-mode
  :mode ("meson\\.build\\'" "meson_options\\.txt\\'"))

;;;; Git

;;;;; Magit

(use-package magit
  :bind (("C-x g" . magit-status)))

;;;;; Current modifications

(use-package diff-hl
  :custom
  (diff-hl-draw-borders nil)
  (diff-hl-side 'left)
  :hook (after-init . global-diff-hl-mode))

;;;; Python
;; Formatting on save is done by `apheleia' (see above), which runs `ruff' to
;; sort imports and format `python-mode' and `python-ts-mode' buffers. Needs
;; `ruff' on the `PATH'.

;; Flymake checks Python with `ruff' when it is installed (the built-in default
;; is `pyflakes').
(use-package python
  :ensure nil
  :defer t
  :config
  (when (executable-find "ruff")
    (setq python-flymake-command
          '("ruff" "check" "--output-format" "concise" "--quiet"
            "--exit-zero" "--stdin-filename" "stdin" "-"))))

;;;; Yaml
(use-package yaml-mode
  :mode ("\\.ya?ml\\'" . yaml-mode))

;;;; Docker
(use-package docker
  :bind ("C-c d" . docker))

(use-package dockerfile-mode
  :mode ("Dockerfile\\'" "\\.dockerfile\\'"))

;;;; Markdown
;; Needs `pandoc'

(use-package markdown-mode
  :mode ("\\.markdown\\'" "\\.md\\'")
  :custom (markdown-command "pandoc"))

;;;; Obsidian
;; Browse and edit an Obsidian vault (plain Markdown files) where the app
;; can't be installed.  The vault is `my/obsidian-vault': found in the usual
;; places, or set per machine with C-c o v (saved in the untracked
;; local/custom.el).
;;
;; Anywhere: C-c o j jump to a note, C-c o s search, C-c o t notes by tag,
;; C-c o c capture, C-c o d daily note, C-c o v set the vault.
;; In a vault note: C-c C-o follow link, C-c C-b backlinks, C-c C-l insert
;; [[wikilink]], C-c o b backlinks panel.

(defun my/obsidian-default-vault ()
  "Return the first usual Obsidian vault location that exists, or nil."
  (let ((icloud "~/Library/Mobile Documents/iCloud~md~obsidian/Documents"))
    (seq-find (lambda (dir) (file-directory-p (expand-file-name ".obsidian" dir)))
              (append '("~/Obsidian" "~/obsidian" "~/Documents/Obsidian"
                        "~/Notes" "~/notes")
                      ;; macOS may deny access to this folder: never fail.
                      (ignore-errors (directory-files icloud t "\\`[^.]"))))))

(defcustom my/obsidian-vault (my/obsidian-default-vault)
  "Directory of the Obsidian vault, or nil if this machine has none."
  :type '(choice (const :tag "None" nil) directory)
  :group 'obsidian)

(defun my/obsidian-vault-p ()
  "Non-nil if `my/obsidian-vault' names an existing directory."
  (and my/obsidian-vault (file-directory-p my/obsidian-vault)))

(defun my/obsidian-vault-setting (file key)
  "Return KEY from the vault's .obsidian/FILE, or nil if unset or empty."
  (let ((json (expand-file-name (concat ".obsidian/" file) my/obsidian-vault)))
    (when (file-readable-p json)
      (let ((value (alist-get key (ignore-errors
                                    (with-temp-buffer
                                      (insert-file-contents json)
                                      (json-parse-buffer :object-type 'alist))))))
        (and (stringp value) (not (string-empty-p value)) value)))))

(defun my/obsidian-use-vault ()
  "Point obsidian.el at `my/obsidian-vault', with the app's note folders."
  (customize-set-variable 'obsidian-directory my/obsidian-vault)
  (let ((new (my/obsidian-vault-setting "app.json" 'newFileFolderPath))
        (daily (my/obsidian-vault-setting "daily-notes.json" 'folder)))
    (setq obsidian-inbox-directory new
          obsidian-daily-notes-directory (or daily new))))

(defun my/obsidian-set-vault (dir)
  "Use DIR as the Obsidian vault on this machine, and remember it."
  (interactive "DObsidian vault: ")
  (unless (file-directory-p dir)
    (user-error "Not a directory: %s" dir))
  (customize-save-variable 'my/obsidian-vault
                           (abbreviate-file-name (directory-file-name dir)))
  (when (featurep 'obsidian)
    (my/obsidian-use-vault)
    (obsidian-rescan-cache)
    (obsidian-start-update-timer)))

(defun my/obsidian-ensure-vault (&rest _)
  "Ask for the vault if this machine has none set."
  (unless (my/obsidian-vault-p)
    (call-interactively #'my/obsidian-set-vault)))

(defun my/obsidian-maybe-enable ()
  "Turn on `obsidian-mode' in Markdown files inside `my/obsidian-vault'."
  (when (and (my/obsidian-vault-p) buffer-file-name
             (file-in-directory-p buffer-file-name my/obsidian-vault))
    (require 'obsidian)
    ;; markdown-mode only recognizes (and highlights) [[wikilinks]] with this.
    (setq-local markdown-enable-wiki-links t)
    (font-lock-flush)
    (obsidian-enable-minor-mode)))

(use-package obsidian
  :defer t
  :hook (markdown-mode . my/obsidian-maybe-enable)
  :bind (("C-c o j" . obsidian-jump)
         ("C-c o s" . obsidian-search)
         ("C-c o t" . obsidian-find-tag)
         ("C-c o c" . obsidian-capture)
         ("C-c o d" . obsidian-daily-note)
         ("C-c o v" . my/obsidian-set-vault)
         :map obsidian-mode-map
         ("C-c C-o" . obsidian-follow-link-at-point)
         ("C-c C-b" . obsidian-backlink-jump)
         ("C-c C-l" . obsidian-insert-wikilink)
         ("C-c o b" . obsidian-backlinks-mode))
  :config
  ;; The vault index is built in temporary buffers: recognize [[wikilinks]]
  ;; there too, or backlinks come back empty.
  (define-advice obsidian-find-links (:around (fn) wiki-links)
    (let ((markdown-enable-wiki-links t))
      (funcall fn)))
  ;; Loading obsidian.el starts a timer that rescans `obsidian-directory'.
  (obsidian-stop-update-timer)
  (when (my/obsidian-vault-p)
    (my/obsidian-use-vault)
    (obsidian-start-update-timer))
  ;; With no vault, an empty `obsidian-directory' would make these commands
  ;; scan the current directory: ask for the vault first.
  (dolist (cmd '(obsidian-jump obsidian-search obsidian-find-tag
                 obsidian-capture obsidian-daily-note))
    (advice-add cmd :before #'my/obsidian-ensure-vault)))

;;;; RST

;;;;; plain
(use-package rst
  :ensure nil
  :mode (("\\.rst\\'" . rst-mode)
         ("\\.rest\\'" . rst-mode)))

;;;;; sphinx
(use-package sphinx-mode
  :after rst)

;;;; Shell scripts

;;;;; Exec rights
;; The snippet below ensures that the execution right is automatically granted to
;; save a shell script file that begins with a `#!' shebang:

(use-package sh-script
  :ensure nil
  :hook (after-save . executable-make-buffer-file-executable-if-script-p))

;;;;; Fish support

(use-package fish-mode
  :mode ("\\.fish\\'"))

;;;; Rust
;; `rust-analyser' must be installed before (https://rust-analyzer.github.io/manual.html#installation)

;;   rustup component add rust-analyzer

;; From https://www.bytedude.com/setting-up-rust-support-in-emacs/
(defun my/rust-eglot-tweaks ()
  "Quieter eglot in Rust buffers only."
  (when (derived-mode-p 'rust-mode 'rustic-mode)
    ;; Prevent automatic syntax checking, which was causing lags and stutters.
    (setq-local eglot-send-changes-idle-time (* 60 60))
    ;; Disable the doc popups in the minibuffer.
    (eldoc-mode -1)))

(use-package rustic
  :defer t
  :custom
  ;; eglot seems to be the best option right now.
  (rustic-lsp-client 'eglot)
  (rustic-format-on-save nil)
  ;; `rust-analyzer' is found on `exec-path' (rustup puts it in ~/.cargo/bin).
  :config
  (add-hook 'eglot-managed-mode-hook #'my/rust-eglot-tweaks))

;;;; Parentheses
(use-package smartparens
  :config
  (smartparens-global-mode)
  ;; (sp-local-pair 'org-mode "*" "*")
  ;; (sp-local-pair 'org-mode "_" "_")
  )

(use-package highlight-parentheses
  :config (global-highlight-parentheses-mode))

;; `show-paren-mode' is on by default; just make it instant.
(setq show-paren-delay 0)

;;;; Pantuml
(use-package plantuml-mode
  :mode ("\\.plantuml\\'")
  :custom
  (plantuml-jar-path my/plantuml-jar)
  ;; Use the `plantuml' executable when installed (e.g. Homebrew), else the jar.
  (plantuml-default-exec-mode (if (executable-find "plantuml") 'executable 'jar)))

;;; Interface

;;;; Theme
(use-package twilight-bright-theme
  :config
  (load-theme 'twilight-bright t))

;;;; Fonts
;; Only applied when the font is installed.
(defun my/set-fonts (&optional _frame)
  "Use JuliaMono when it is available."
  (when (display-graphic-p)
    (when (find-font (font-spec :family "JuliaMono"))
      (set-face-attribute 'default nil :family "JuliaMono"))
    (when (find-font (font-spec :family "JuliaMono Aile"))
      (set-face-attribute 'variable-pitch nil :family "JuliaMono Aile"))))

(my/set-fonts)
;; Also for frames created later (e.g. emacsclient with a daemon).
(add-hook 'after-make-frame-functions #'my/set-fonts)

;;;; Better display for text
(use-package olivetti
  :defer t
  :config
  (setq olivetti-body-width 0.7)
  (setq olivetti-minimum-body-width 80)
  (setq olivetti-recall-visual-line-mode-entry-state t))

;;;; Which-key
(use-package which-key
  :ensure nil ; built in since Emacs 30
  :hook (after-init . which-key-mode))

;;;; Regular expressions
(use-package visual-regexp-steroids
  :commands vr/replace)

;;;; Casual
(use-package casual
  :defer t
  :init
  ;; The menus are autoloaded: bind them as soon as each mode's map exists.
  (with-eval-after-load 'dired
    (keymap-set dired-mode-map "C-o" #'casual-dired-tmenu)
    (keymap-set dired-mode-map "s" #'casual-dired-sort-by-tmenu))
  (with-eval-after-load 'org-agenda
    (keymap-set org-agenda-mode-map "C-o" #'casual-agenda-tmenu)
    (keymap-set org-agenda-mode-map "M-J" #'org-agenda-clock-goto)))

;;;; Multiple-cursors
;; "C-c m" is taken by `consult-mode-command', which silently overrode the
;; old "C-c m c" binding; use the key suggested by multiple-cursors instead.
(use-package multiple-cursors
  :bind (("C-S-c C-S-c" . mc/edit-lines)))

;;;; Dimmer
;; https://github.com/gonewest818/dimmer.el

(use-package dimmer
  :custom
  (dimmer-adjustment-mode :background)
  (dimmer-fraction 0.1)
  :config
  (dimmer-configure-which-key)
  (dimmer-configure-magit)
  (dimmer-mode))

;; Note:
;; `dimmer-adjustment-mode' is set to `:background' to avoid a `Wrong type argument: stringp, reset' with emacs 29, see https://github.com/gonewest818/dimmer.el/issues/69

;;;; Dired
(use-package dired
  :ensure nil
  :config
  (when (eq system-type 'darwin)
    (setq dired-use-ls-dired nil)))

;;; Dashboard
;; nerd-icons needs a Nerd Font (all-the-icons needed its own fonts, which
;; were not installed, so the dashboard icons could not display).
(use-package nerd-icons
  :defer t
  :config
  (let ((family (seq-find (lambda (f) (find-font (font-spec :family f)))
                          '("Symbols Nerd Font Mono" "FiraCode Nerd Font Mono"
                            "Cousine Nerd Font Mono"))))
    (when family
      (setq nerd-icons-font-family family))))

(use-package dashboard
  :demand t
  :custom
  (dashboard-banner-logo-title "Welcome to Emacs")
  (dashboard-startup-banner 'logo)
  (dashboard-set-init-info t)
  (dashboard-icon-type 'nerd-icons)
  (dashboard-set-heading-icons t)
  (dashboard-set-file-icons t)
  (dashboard-items '((recents . 5)
                     (agenda  . 5)
                     (custom)))
  :config
  ;; A centered date and clock, refreshed every 20 seconds while visible.
  (defun my/dashboard-center (str)
    "Return STR padded to be centered in the selected window."
    (concat (make-string (max 0 (/ (- (window-body-width) (string-width str)) 2)) ?\s)
            str))

  (defun my/dashboard-insert-clock (_list-size)
    (let ((face '(:weight bold :foreground "#6c4c7b")))
      (insert (propertize (my/dashboard-center (format-time-string "%a %d %b %Y")) 'font-lock-face face))
      (newline)
      (insert (propertize (my/dashboard-center (format-time-string "%H:%M")) 'font-lock-face face))))

  (add-to-list 'dashboard-item-generators '(custom . my/dashboard-insert-clock))

  (defvar my/dashboard-timer nil)
  (defun my/dashboard-schedule-refresh ()
    (when (timerp my/dashboard-timer)
      (cancel-timer my/dashboard-timer))
    (setq my/dashboard-timer
          (run-at-time 20 nil
                       (lambda ()
                         (setq my/dashboard-timer nil)
                         (when (string= (buffer-name (window-buffer)) dashboard-buffer-name)
                           (dashboard-refresh-buffer))))))
  (add-hook 'dashboard-mode-hook #'my/dashboard-schedule-refresh)

  (dashboard-setup-startup-hook))

;;; Features

;;;; Consult
;; https://github.com/minad/consult

;; Example configuration for Consult
(use-package consult
  ;; Replace bindings. Lazily loaded due by `use-package'.
  :bind (;; C-c bindings (mode-specific-map)
         ("C-c h" . consult-history)
         ("C-c m" . consult-mode-command)
         ("C-c k" . consult-kmacro)
         ;; C-x bindings (ctl-x-map)
         ("C-x M-:" . consult-complex-command)     ;; orig. repeat-complex-command
         ("C-x b" . consult-buffer)                ;; orig. switch-to-buffer
         ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
         ("C-x 5 b" . consult-buffer-other-frame)  ;; orig. switch-to-buffer-other-frame
         ("C-x r b" . consult-bookmark)            ;; orig. bookmark-jump
         ("C-x p b" . consult-project-buffer)      ;; orig. project-switch-to-buffer
         ;; Custom M-# bindings for fast register access
         ("M-#" . consult-register-load)
         ("M-'" . consult-register-store)          ;; orig. abbrev-prefix-mark (unrelated)
         ("C-M-#" . consult-register)
         ;; Other custom bindings
         ("M-y" . consult-yank-pop)                ;; orig. yank-pop
         ;; M-g bindings (goto-map)
         ("M-g e" . consult-compile-error)
         ("M-g f" . consult-flymake)
         ("M-g g" . consult-goto-line)             ;; orig. goto-line
         ("M-g M-g" . consult-goto-line)           ;; orig. goto-line
         ("M-g o" . consult-outline)               ;; Alternative: consult-org-heading
         ("M-g m" . consult-mark)
         ("M-g k" . consult-global-mark)
         ("M-g i" . consult-imenu)
         ("M-g I" . consult-imenu-multi)
         ;; M-s bindings (search-map)
         ("M-s d" . consult-find)
         ("M-s D" . consult-locate)
         ("M-s g" . consult-grep)
         ("M-s G" . consult-git-grep)
         ("M-s r" . consult-ripgrep)
         ("M-s l" . consult-line)
         ("M-s L" . consult-line-multi)
         ("M-s k" . consult-keep-lines)
         ("M-s u" . consult-focus-lines)
         ;; Isearch integration
         ("M-s e" . consult-isearch-history)
         :map isearch-mode-map
         ("M-e" . consult-isearch-history)         ;; orig. isearch-edit-string
         ("M-s e" . consult-isearch-history)       ;; orig. isearch-edit-string
         ("M-s l" . consult-line)                  ;; needed by consult-line to detect isearch
         ("M-s L" . consult-line-multi)            ;; needed by consult-line to detect isearch
         ;; Minibuffer history
         :map minibuffer-local-map
         ("M-s" . consult-history)                 ;; orig. next-matching-history-element
         ("M-r" . consult-history))                ;; orig. previous-matching-history-element

  ;; Enable automatic preview at point in the *Completions* buffer. This is
  ;; relevant when you use the default completion UI.
  :hook (completion-list-mode . consult-preview-at-point-mode)

  ;; The :init configuration is always executed (Not lazy)
  :init

  ;; Optionally configure the register formatting. This improves the register
  ;; preview for `consult-register', `consult-register-load',
  ;; `consult-register-store' and the Emacs built-ins.
  (setq register-preview-delay 0.5
        register-preview-function #'consult-register-format)

  ;; Optionally tweak the register preview window.
  ;; This adds thin lines, sorting and hides the mode line of the window.
  (advice-add #'register-preview :override #'consult-register-window)

  ;; Use Consult to select xref locations with preview
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)

  ;; Configure other variables and modes in the :config section,
  ;; after lazily loading the package.
  :config

  ;; Optionally configure preview. The default value
  ;; is 'any, such that any key triggers the preview.
  ;; (setq consult-preview-key 'any)
  ;; (setq consult-preview-key (kbd "M-."))
  ;; (setq consult-preview-key (list (kbd "<S-down>") (kbd "<S-up>")))
  ;; For some commands and buffer sources it is useful to configure the
  ;; :preview-key on a per-command basis using the `consult-customize' macro.
  (consult-customize
   consult-theme :preview-key '(:debounce 0.2 any)
   consult-ripgrep consult-git-grep consult-grep
   consult-bookmark consult-recent-file consult-xref
   consult-source-bookmark consult-source-file-register
   consult-source-recent-file consult-source-project-recent-file
   ;; :preview-key (kbd "M-.")
   :preview-key '(:debounce 0.4 any))

  ;; Optionally configure the narrowing key.
  ;; Both < and C-+ work reasonably well.
  (setq consult-narrow-key "<") ;; (kbd "C-+")

  ;; Optionally make narrowing help available in the minibuffer.
  ;; You may want to use `embark-prefix-help-command' or which-key instead.
  ;; (define-key consult-narrow-map (vconcat consult-narrow-key "?") #'consult-narrow-help)

  ;; By default `consult-project-function' uses `project-root' from project.el.
  ;; Optionally configure a different project root function.
  ;; There are multiple reasonable alternatives to chose from.
  ;;;; 1. project.el (the default)
  ;; (setq consult-project-function #'consult--default-project--function)
  ;;;; 2. projectile.el (projectile-project-root)
  ;; (autoload 'projectile-project-root "projectile")
  ;; (setq consult-project-function (lambda (_) (projectile-project-root)))
  ;;;; 3. vc.el (vc-root-dir)
  ;; (setq consult-project-function (lambda (_) (vc-root-dir)))
  ;;;; 4. locate-dominating-file
  ;; (setq consult-project-function (lambda (_) (locate-dominating-file "." ".git")))
  )

(use-package consult-dir
  :bind (("C-x C-d" . consult-dir)
         :map minibuffer-local-completion-map
         ("C-x C-d" . consult-dir)
         ("C-x C-j" . consult-dir-jump-file)))

(use-package consult-eglot
  :after eglot
  :commands consult-eglot-symbols)

(use-package consult-org-roam
  :after org-roam
  :custom
  ;; Use `ripgrep' for searching with `consult-org-roam-search'
  (consult-org-roam-grep-func #'consult-ripgrep)
  ;; Configure a custom narrow key for `consult-buffer'
  (consult-org-roam-buffer-narrow-key ?r)
  ;; Display org-roam buffers right after non-org-roam buffers
  ;; in consult-buffer (and not down at the bottom)
  (consult-org-roam-buffer-after-buffers t)
  :config
  (consult-org-roam-mode 1)
  ;; Eventually suppress previewing for certain functions
  (consult-customize
   consult-org-roam-forward-links
   :preview-key (kbd "M-."))
  :bind
  ;; Define some convenient keybindings as an addition
  ("C-c n e" . consult-org-roam-file-find)
  ("C-c n b" . consult-org-roam-backlinks)
  ;; "C-c n l" stays `org-roam-buffer-toggle'
  ("C-c n L" . consult-org-roam-forward-links)
  ("C-c n r" . consult-org-roam-search))

;;;;; Marginalia
;; https://github.com/minad/marginalia

;; Enable rich annotations using the Marginalia package
(use-package marginalia
  ;; Either bind `marginalia-cycle' globally or only in the minibuffer
  :bind (("M-A" . marginalia-cycle)
         :map minibuffer-local-map
         ("M-A" . marginalia-cycle))

  ;; The :init configuration is always executed (Not lazy!)
  :init

  ;; Must be in the :init section of use-package such that the mode gets
  ;; enabled right away. Note that this forces loading the package.
  (marginalia-mode))

(use-package embark

  :bind
  (("C-." . embark-act)         ;; pick some comfortable binding
   ("C-;" . embark-dwim)        ;; good alternative: M-.
   ("C-h B" . embark-bindings)) ;; alternative for `describe-bindings'

  :init

  ;; Optionally replace the key help with a completing-read interface
  (setq prefix-help-command #'embark-prefix-help-command)

  :config

  ;; Hide the mode line of the Embark live/completions buffers
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none)))))

;; Consult users will also want the embark-consult package.
(use-package embark-consult
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))

;;;;; Vertigo
;; Enable vertico
(use-package vertico
  :init
  (vertico-mode)

  ;; Different scroll margin
  ;; (setq vertico-scroll-margin 0)

  ;; Show more candidates
  ;; (setq vertico-count 20)

  ;; Grow and shrink the Vertico minibuffer
  ;; (setq vertico-resize t)

  ;; Optionally enable cycling for `vertico-next' and `vertico-previous'.
  ;; (setq vertico-cycle t)
  )

;; Persist history over Emacs restarts. Vertico sorts by history position.
(use-package savehist
  :ensure nil
  :init
  (savehist-mode))

;; A few more useful configurations...
(use-package emacs
  :ensure nil
  :init
  ;; Add prompt indicator to `completing-read-multiple'.
  ;; Emacs 31 does this natively (`crm-prompt').
  (when (< emacs-major-version 31)
    (defun crm-indicator (args)
      (cons (format "[CRM%s] %s"
                    (replace-regexp-in-string
                     "\\`\\[.*?]\\*\\|\\[.*?]\\*\\'" ""
                     crm-separator)
                    (car args))
            (cdr args)))
    (advice-add #'completing-read-multiple :filter-args #'crm-indicator))

  ;; Do not allow the cursor in the minibuffer prompt
  (setq minibuffer-prompt-properties
        '(read-only t cursor-intangible t face minibuffer-prompt))
  (add-hook 'minibuffer-setup-hook #'cursor-intangible-mode)

  ;; Emacs 28: Hide commands in M-x which do not work in the current mode.
  ;; Vertico commands are hidden in normal buffers.
  ;; (setq read-extended-command-predicate
  ;;       #'command-completion-default-include-p)

  ;; Enable recursive minibuffers
  (setq enable-recursive-minibuffers t))

;; Optionally use the `orderless' completion style.
(use-package orderless
  :init
  ;; Configure a custom style dispatcher (see the Consult wiki)
  ;; (setq orderless-style-dispatchers '(+orderless-dispatch)
  ;;       orderless-component-separator #'orderless-escapable-split-on-space)
  (setq completion-styles '(orderless flex)
        completion-category-defaults nil
        completion-category-overrides '((file (styles partial-completion)) (eglot (styles . (orderless flex))))))

;;;; Completion
;; `corfu' is used

(use-package corfu
  ;; Optional customizations
  :custom
  (corfu-cycle t)                ;; Enable cycling for `corfu-next/previous'
  (corfu-auto t)                 ;; Enable auto completion
  ;; (corfu-separator ?\s)          ;; Orderless field separator
  ;; (corfu-quit-at-boundary nil)   ;; Never quit at completion boundary
  ;; (corfu-quit-no-match nil)      ;; Never quit, even if there is no match
  ;; (corfu-preview-current nil)    ;; Disable current candidate preview
  ;; (corfu-preselect-first nil)    ;; Disable candidate preselection
  ;; (corfu-on-exact-match nil)     ;; Configure handling of exact matches
  ;; (corfu-scroll-margin 5)        ;; Use scroll margin

  ;; Enable Corfu only for certain modes.
  ;; :hook ((prog-mode . corfu-mode)
  ;;        (shell-mode . corfu-mode)
  ;;        (eshell-mode . corfu-mode))

  :bind (:map corfu-map
              ("C-j" . corfu-next)
              ("C-k" . corfu-previous)
              ("TAB" . corfu-insert)
              ("RET" . nil))

  ;; Recommended: Enable Corfu globally.
  ;; This is recommended since Dabbrev can be used globally (M-/).
  ;; See also `corfu-excluded-modes'.
  :init
  (global-corfu-mode)
  (global-set-key (kbd "M-i") #'completion-at-point)
  )

;;;; Indent

;;;;; Indent
(use-package indent-tools
  :bind (("C-c >" . indent-tools-hydra/body))
  :config
  ;; The hydra calls helm-imenu and undo-tree-undo, which are not installed.
  ;; `eval' delays expanding `defhydra+' until indent-tools is loaded: the
  ;; macro needs the hydra's definition, and when hydra is already loaded
  ;; (e.g. right after installing packages) loading init.el would otherwise
  ;; expand it eagerly and fail.
  (eval '(defhydra+ indent-tools-hydra ()
           ("i" consult-imenu)
           ("_" undo))
        t))

;;;;; editor config
(use-package editorconfig
  :defer 0.3
  :config (editorconfig-mode 1))

;;;; eglot

;;;;; Core
(use-package eglot
  :ensure nil
  :defer t
  ;; Completion styles for eglot are set with orderless above.
  :hook ((c-mode c++-mode c-ts-mode c++-ts-mode) . eglot-ensure)
  :init
  ;; Language servers installed by lsp-servers.sh
  (add-to-list 'exec-path (expand-file-name "~/opt/lsp-tools/bin")))

;;;; Flymake
;; Built-in checker. eglot reports its diagnostics through it, and Emacs ships
;; backends for Emacs Lisp (byte-compile, checkdoc), Python (ruff, see above),
;; shell (shellcheck), C/C++ (compiler) and more.
(use-package flymake
  :ensure nil
  :hook (prog-mode . flymake-mode)
  :bind (:map flymake-mode-map
         ("M-n" . flymake-goto-next-error)
         ("M-p" . flymake-goto-prev-error)
         ("C-c !" . flymake-show-buffer-diagnostics))
  :custom
  (flymake-no-changes-timeout 0.5)
  (flymake-mode-line-lighter "FM")
  :config
  ;; elisp-flymake-byte-compile only runs in trusted files (Emacs 30+):
  ;; trust this configuration directory.
  (add-to-list 'trusted-content (abbreviate-file-name user-emacs-directory))
  ;; Let the byte-compile check find installed packages (it runs in a
  ;; separate Emacs that only sees the file's own directory by default).
  (setq elisp-flymake-byte-compile-load-path (cons "./" load-path)))

;;;; Jinx
;; https://github.com/minad/jinx

;; Jinx a just-in-time spell-checker.
;; It requires `enchant'.

;; On mac:
;;   brew install enchant

(use-package jinx
  :hook (emacs-startup . global-jinx-mode)
  :bind (("M-$" . jinx-correct)
         ("C-M-$" . jinx-languages))
  :config
  ;; Show jinx suggestions in a grid.
  (require 'vertico-multiform)
  (add-to-list 'vertico-multiform-categories
               '(jinx grid (vertico-grid-annotate . 20)))
  (vertico-multiform-mode 1))

;;; Org

;;;; Main config
(use-package org
  :mode (("\\.org\\'" . org-mode)
         ("\\.org\\.draft\\'" . org-mode))

  :config
  (require 'org-inlinetask)

  :custom
  (org-ctrl-k-protect-subtree 'error)
  (org-startup-indented t)
  (org-catch-invisible-edits 'smart)
  (org-display-remote-inline-images 'cache)
  (org-insert-heading-respect-content t)
  (org-list-allow-alphabetical t)
  (org-hide-emphasis-markers t)
  (org-use-sub-superscripts '{})
  (org-use-speed-commands t)
  (org-yank-folded-subtrees t)
  (org-yank-adjusted-subtrees t)

  :bind
  (("C-c a" . org-agenda)
   ("C-c c" . org-capture)
   ("C-c b" . org-switchb)
   ("C-c i" . (lambda () "Open inbox capture window"
                (interactive)
                (org-capture nil "i")))
   ("C-c l" . org-store-link)
   ("C-c r" . org-refile)
   ;; Skeletons
   (:map org-mode-map
         ("C-c C-x h" . org-toggle-link-display)
         ("C-c C-s" . org-schedule))
   )
  )

(with-eval-after-load 'org
  (setq org-special-ctrl-a/e t
        org-special-ctrl-k t
        org-todo-keywords '((sequence "TODO(t)" "NEXT(n)" "INPROGRESS(p)" "|" "DONE(d!)" "CANCELED(c@/!)")
                            (sequence "WAITING(w@/!)" "SOMEDAY(s)" "|" "CANCELED(c@/!)" "MEETING(m)")
                            (sequence "IDEA(i)" "|" "CANCELED(c@/!)"))
        ;; The state is spelled CANCELED (see `org-todo-keywords'); the tag stays CANCELLED.
        org-todo-state-tags-triggers '(("CANCELED" ("CANCELLED" . t))
                                       ("WAITING" ("WAITING" . t))
                                       (done ("WAITING"))
                                       ("TODO" ("WAITING") ("CANCELLED"))
                                       ("NEXT" ("WAITING") ("CANCELLED"))
                                       ("DONE" ("WAITING") ("CANCELLED")))
        org-use-tag-inheritance t
        org-tag-alist '(("Research") ("Collab") ("Teaching") ("Codesign")
                        ("Kokkos") ("C++") ("Rust") ("Arcane")
                        ("docs") ("code") ("review")
                        (:startgroup . nil)
                        ("#home" . ?h) ("#work" . ?w)
                        (:endgroup . nil)
                        (:startgroup . nil)
                        ("#link" . ?i) ("#read" . ?r) ("#project" . ?p)
                        (:endgroup . nil))
        org-log-done 'time
        org-log-redeadline 'time
        org-log-reschedule 'time
        org-log-into-drawer t
        org-enforce-todo-dependencies t
        org-refile-allow-creating-parent-nodes 'confirm
        org-columns-default-format "%80ITEM(Task) %TODO %3PRIORITY %10Effort(Effort){:} %10CLOCKSUM"
        org-fontify-whole-heading-line t
        org-pretty-entities t
        org-ellipsis " ⤵"
        org-archive-location (concat org-completed-dir "/%s::datetree/")
        org-use-property-inheritance t
        org-priority-faces '((?A . "#ff2600")
                             (?B . "#ff5900")
                             (?C . "#ff9200")
                             (?D . "#747474"))
        org-global-properties (quote (("EFFORT_ALL" . "0:15 0:30 0:45 1:00 2:00 3:00 4:00 5:00 6:00 0:00")
                                      ("STYLE_ALL" . "habit")))
        org-blank-before-new-entry '((heading . t)
                                     (plain-list-item . nil))))

;;;;; Org-agenda

(use-package org-super-agenda
  :after org
  :custom
  (org-agenda-include-diary t)
  (org-agenda-custom-commands
   '(("z" "Zall"
      ((agenda "" ((org-agenda-span 'day)
                   (org-super-agenda-groups
                    '((:name "Today"
                             :time-grid t
                             :date today
                             :todo "TODAY"
                             :scheduled today
                             :order 1)))))
       (alltodo "" ((org-agenda-overriding-header "")
                    (org-super-agenda-groups
                     '((:name "Next to do"
                              :todo "NEXT"
                              :order 1)
                       (:name "Important"
                              :tag "Important"
                              :priority "A"
                              :order 6)
                       (:name "Due Today"
                              :deadline today
                              :order 2)
                       (:name "Due Soon"
                              :deadline future
                              :order 8)
                       (:name "Overdue"
                              :deadline past
                              :order 7)
                       (:name "Projects"
                              :tag "Project"
                              :order 14)
                       (:name "Waiting"
                              :todo "WAITING"
                              :order 20)))))))
     ("g" "Grouped by project"
      ((agenda "" ((org-agenda-span 'week)
		   (org-super-agenda-groups
		    '((:auto-group t)))))))
     ("b" "Best"
      ((agenda "" ((org-agenda-span 'week)
		   (org-super-agenda-groups
		    '((:log t)  ; Automatically named "Log"
		      (:name "Schedule"
			     :time-grid t)
		      (:name "Today"
			     :scheduled today)
		      (:habit t)
		      (:name "Due today"
			     :deadline today)
		      (:name "Overdue"
			     :deadline past)
		      (:name "Due soon"
			     :deadline future)
		      (:name "Unimportant"
			     :todo ("SOMEDAY" "MAYBE" "CHECK" "TO-READ" "TO-WATCH")
			     :order 100)
		      (:name "Waiting..."
			     :todo "WAITING"
			     :order 98)
		      (:name "Scheduled earlier"
			     :scheduled past)))))))))
  :config
  ;; Only existing files: a missing one makes org prompt "[R]emove from list
  ;; or [A]bort?", which blocks startup when the dashboard builds its agenda.
  (setq org-agenda-files
        (seq-filter #'file-exists-p
                    (list org-projects-dir org-home-projects-dir
                          org-inbox-file org-icalendar-file)))
  (setq org-agenda-skip-unavailable-files t)
  (org-super-agenda-mode))

;;;;; Contacts
;; https://www.reddit.com/r/emacs/comments/8toivy/tip_how_to_manage_your_contacts_with_orgcontacts/

(use-package org-contacts
  :after org
  :config
  (dolist (file (list org-friends-file org-people-file))
    (when (file-exists-p file)
      (add-to-list 'org-contacts-files file))))

;;;;; Calendar and holidays
(use-package calendar
  :ensure nil
  :defer t
  :custom
  (diary-file (expand-file-name "diary" user-emacs-directory))
  (calendar-mark-holidays-flag t)
  (calendar-mark-diary-entries-flag nil)
  (calendar-date-style 'iso))

;; French holidays, from https://irfu.cea.fr/Pisp/vianney.lebouteiller/emacs.html

;;French holidays
(defconst french-holiday
      '((holiday-fixed 1 1 "Jour de l'an")
        (holiday-fixed 5 8 "Victoire 45")
        (holiday-fixed 7 14 "Fête nationale")
        (holiday-fixed 8 15 "Assomption")
        (holiday-fixed 11 1 "Toussaint")
        (holiday-fixed 11 11 "Armistice 18")
        (holiday-easter-etc 1 "Lundi de Pâques")
        (holiday-easter-etc 39 "Ascension")
        (holiday-easter-etc 50 "Lundi de Pentecôte")
        (holiday-fixed 1 6 "Épiphanie")
        (holiday-fixed 2 2 "Chandeleur")
        (holiday-fixed 2 14 "Saint Valentin")
        (holiday-fixed 5 1 "Fête du travail")
        (holiday-fixed 5 8 "Commémoration de la capitulation de l'Allemagne en 1945")
        (holiday-fixed 6 21 "Fête de la musique")
        (holiday-fixed 11 2 "Commémoration des fidèles défunts")
        (holiday-fixed 12 25 "Noël")
        ;; fêtes à date variable
        (holiday-easter-etc 0 "Pâques")
        (holiday-easter-etc 49 "Pentecôte")
        (holiday-easter-etc -47 "Mardi gras")
        (holiday-float 6 0 3 "Fête des pères") ;; troisième dimanche de juin
        ;; Fête des mères
        (holiday-sexp
         '(if (equal
               ;; Pentecôte
               (holiday-easter-etc 49)
               ;; Dernier dimanche de mai
               (holiday-float 5 0 -1 nil))
              ;; -> Premier dimanche de juin si coïncidence
              (car (car (holiday-float 6 0 1 nil)))
            ;; -> Dernier dimanche de mai sinon
            (car (car (holiday-float 5 0 -1 nil))))
         "Fête des mères"))
  "French holidays and celebrations.")

(setq calendar-holidays french-holiday)

;;;;; Org-babel
(with-eval-after-load 'org
  (setq org-confirm-babel-evaluate nil)
  (setq org-src-fontify-natively t)
  (setq org-src-preserve-indentation t)
  (setq org-src-persistent-message nil)
  (setq org-src-window-setup 'current-window)

  (org-babel-do-load-languages 'org-babel-load-languages
                               '(
                                 (C . t)
                                 (ditaa . t)
                                 (emacs-lisp . t)
                                 (latex . t)
                                 (plantuml . t)
                                 (python . t)
                                 (shell . t)
                                 ))
  ;; Prefer the executables (Homebrew or distro packages) over jars.
  (if (executable-find "ditaa")
      (setq org-ditaa-default-exec-mode 'ditaa)
    (setq org-ditaa-jar-path
          (my/first-existing-file "/usr/share/ditaa/ditaa.jar"
                                  "/usr/share/java/ditaa.jar"
                                  org-ditaa-jar-path)))
  (setq org-plantuml-jar-path my/plantuml-jar)
  (when (executable-find "plantuml")
    (setq org-plantuml-exec-mode 'plantuml)))

;;;;; Org-Latex
(with-eval-after-load 'ox-latex
  (require 'ox-beamer)
  (setq org-latex-hyperref-template nil)
  (setq org-latex-src-block-backend 'minted)
  (setq org-latex-minted-options
	'(("mathescape" "true")
	  ("escapeinside" "@@")
	  ("breaklines" "true")
	  ("fontsize" "\\tiny")))
  (setq org-latex-compiler "xelatex")
  (defcustom org-latex-minted-from-org-p 't
    "If non-nil, then included minted in `org-latex-packages-alist'
      and get options from `org-latex-minted-options'."
    :type 'boolean
    :group 'org-export-latex
    :version "26.1"
    :package-version '(Org . "9.0"))

  (defun org-latex-toggle-minted-from-org ()
    "Toggle `org-latex-minted-from-org-p'."
    (interactive)
    (cl-flet ((nominted (pkg) (not (string= (cadr pkg) "minted"))))
      (if (not org-latex-minted-from-org-p)
          (setq org-latex-packages-alist
                (append org-latex-packages-alist '(("newfloat" "minted"))))
        (setq org-latex-packages-alist (seq-filter #'nominted org-latex-packages-alist)))
      (setq org-latex-minted-from-org-p (not org-latex-minted-from-org-p))
      (message "org minted %s" (if org-latex-minted-from-org-p
                                   "enabled" "disabled"))))
  ;; Latex process
  (setq oxl-process-bibtex
        '("latexmk -pdflatex='pdflatex -interaction=nonstopmode -shell-escape' -synctex=1 -pdf -bibtex -f %f"))

  (setq oxl-process-biber
        '("latexmk -pdflatex='pdflatex -interaction=nonstopmode -shell-escape' -synctex=1 -pdf -biber -f %f"))

  (setq oxl-process-xelatex
        '("latexmk -pdf -shell-escape -xelatex -f %f"))

  (setq oxl-process-lualatex
        '("latexmk -pdf -synctex=1 -shell-escape -lualatex -f %f"))

  (defcustom org-latex-pdf-engines
    '(("lualatex" . oxl-process-lualatex)
      ("xelatex" . oxl-process-xelatex)
      ("pdflatex" . (oxl-process-bibtex oxl-process-biber)))
    "A list of LaTeX commands available to run when
      `org-latex-export-to-pdf' is invoked."
    :type '(choice (cons string symbol) (cons string (repeat symbol)))
    :group 'org-export-latex
    :version "26.1")

  (defun org-latex-pdf-process-set (compiler)
    (interactive
     (list (completing-read "Compiler: " org-latex-pdf-engines)))
    (if (member compiler org-latex-compilers)
        (let ((process (cdr (assoc compiler org-latex-pdf-engines))))
          (setq org-latex-pdf-process (symbol-value
                                       (if (listp process)
                                           (intern (completing-read "Process:" process))
                                         process))
                org-latex-compiler compiler))
      (error "%s not in `org-latex-compilers'" compiler)))
  ;; Files removed after export (aux/log files are kept on purpose).
  (setq org-latex-logfiles-extensions
        '("acn" "ind" "ilg" "ist" "glo" "tex" "synctex.gz")))

;;;;; org links

;; Store org-links from `magit':
;;   M-x org-link-store   # From a magit buffer
;;   M-x org-insert-link  # In the org file

;; This package is quite slow to load, force defer.
(use-package orgit
  :after org magit
  :defer t)

;;;;; Org-modern
(use-package org-modern
  :hook (org-mode . org-modern-mode)
  :config
  (when (find-font (font-spec :family "JuliaMono"))
    (set-face-attribute 'org-modern-symbol nil :family "JuliaMono")))

;;;;; Org-sidebar
;; For a nice org-mode outline.

(use-package org-sidebar
  :after org
  :defer t)

;;;;; Org-plugins
;; Useful for `org-collector'

(use-package org-contrib
  :after org
  :config
  (require 'org-collector))

;;;;; mermaid
(use-package mermaid-mode
  :defer t)
(use-package ob-mermaid
  :after org
  :defer t
  :config
  (setq ob-mermaid-cli-path
        (or (executable-find "mmdc")
            (expand-file-name "~/opt/node_modules/.bin/mmdc"))))

;;;;; gnuplot
(use-package gnuplot
  :defer t)

;;;;; latex
(use-package latex
  :ensure auctex
  :mode
  ("\\.tex\\'" . latex-mode)
  :bind
  (:map LaTeX-mode-map
        ("C-c C-r" . reftex-query-replace-document)
        ("C-c C-g" . reftex-grep-document))
  :config
  (setq-default TeX-master nil ; by each new file AUCTEX will ask for a master fie.
                TeX-PDF-mode t
                TeX-engine 'xetex)     ; optional

  (setq TeX-auto-save t
        TeX-save-query nil       ; don't prompt for saving the .tex file
        TeX-parse-self t
        TeX-show-compilation nil  ; if `t`, automatically shows compilation log
        LaTeX-babel-hyphen nil  ; Disable language-specific hyphen insertion.
        )
  (add-hook 'LaTeX-mode-hook 'reftex-mode)
  ;; Add standard Sweave file extensions to the list of files recognized  by AuCTeX.
  (add-hook 'TeX-mode-hook (lambda () (reftex-isearch-minor-mode)))
  )

;;;;; Pandoc
(use-package ox-pandoc
  :disabled
  :after (:all ox)
  :custom
  (org-pandoc-options '((standalone . t)))
  :demand t
  :config
  (defun ox-pandoc--pdf-engine ()
    "Set the default latex pdf engine to the one set by `org-latex-pdf-process'. "
    (let ((syms (mapcar (lambda (x) (if (listp x) (if (listp (cdr x)) (cadr x) (cdr x)))) org-latex-pdf-engines))
          (pred (lambda (sym) (eq (symbol-value sym) org-latex-pdf-process)))
          (prefix "oxl-process-"))
      (cadr (split-string (symbol-name (car (seq-filter pred syms))) prefix))))

  (setq org-pandoc-options-for-beamer-pdf
        `((pdf-engine . ,(ox-pandoc--pdf-engine)))
        org-pandoc-options-for-latex-pdf
        `((pdf-engine . ,(ox-pandoc--pdf-engine))))

  (defun org-pandoc-pdf-engine-set (compiler)
    "Set the latex pdf engine for `org-pandoc-export-to-latex-pdf'."
    (interactive
     (list (completing-read "Compiler: " org-latex-compilers)))
    (setq org-pandoc-options-for-beamer-pdf
          `((pdf-engine . ,compiler))
          org-pandoc-options-for-latex-pdf
          `((pdf-engine . ,compiler))))
  ;; Open MS .doc?x files with system viewer.
  (when (symbolp 'org-file-apps)
    (add-to-list 'org-file-apps '("\\.docx?\\'" . system))))

;;;; ref
(use-package citar
  :if (file-exists-p org-roam-bibfile)
  :bind (("C-c n o" . citar-open)
         ;; "C-c r" stays `org-refile'; in Org, C-c C-x @ also inserts
         ;; citations through citar.
         ("C-c n c" . citar-insert-citation)
         :map minibuffer-local-map
         ("M-b" . citar-insert-preset))
  :custom
  (org-cite-global-bibliography (list org-roam-bibfile))
  (org-cite-insert-processor 'citar)
  (org-cite-follow-processor 'citar)
  (org-cite-activate-processor 'citar)
  (org-cite-csl-styles-dir
   (expand-file-name "~/Zotero/styles/"))
  (citar-bibliography org-cite-global-bibliography))

(use-package citar-embark
  :after citar embark
  :no-require
  :config (citar-embark-mode))

(use-package citar-org-roam
  :after citar org-roam
  :if (file-exists-p org-roam-bibfile)
  :custom
  (citar-org-roam-subdir "resource/references")
  :config
  (citar-org-roam-mode))

;;;; Roam
;; For `zettelkasten' notes.

;; Requires:
;; - `sqlite3'
;; - `graphviz' for `dot'

;; From https://systemcrafters.net/build-a-second-brain-in-emacs/capturing-notes-efficiently/

(use-package org-roam
  :if (file-directory-p org-roam-directory)
  :defer t
  :init
  ;; Key bindings work right away (autoloads); org-roam itself loads with
  ;; org, so the DB autosync and the DONE->daily hook below are active.
  (with-eval-after-load 'org (require 'org-roam))
  :custom
  (org-roam-capture-templates
   '(("d" "default" plain "%?"
      :if-new (file+head "%<%Y%m%d%H%M%S>-${slug}.org" "#+title: ${title}\n#+date: %U\n")
      :unnarrowed t)
     ("p" "person" plain "* ${title}%?\n:PROPERTIES:\n:POSITION:\n:EMAIL:\n:ID: %(shell-command-to-string \"uuidgen\")\n:END:"
      :if-new (file+head "people.org"
                         "#+title: Contacts\n#+date: %U\n#+filetags: :people:\n# -*- mode: Org; org-use-property-inheritance: (\"Company\") -*-\n* To Sort")
      :unnarrowed t)
     ("w" "Work project" plain "* Goals\n\n%?\n\n* Tasks\n\n** TODO Add initial tasks\n\n* Dates\n\n"
      :if-new (file+head "projects/%<%Y%m%d%H%M%S>-${slug}.org" "#+title: ${title}\n#+category: ${title}\n#+filetags: :Project:\n")
      :unnarrowed t)
     ("i" "inbox" plain "* %?\n:PROPERTIES:\n:CREATED:%U\n:END:\n\n%i\n\nFrom: %a"
      :if-new (file+head "Inbox.org" "#+title: Inbox\n")
      :immediate-finish t)

     ("f" "friend" entry "* ${title}%?\n:PROPERTIES:\n:BIRTHDAY: %^{YYYY-MM-DD}t\n:NICKNAME:\n:GROUP:\n:EMAIL:\n:ADDRESS:\n:END:"
      :target (file+head "home/friends.org"
                         "#+title: Friends and Family\n#+date: %U\n#+filetags: :people:#home:\n")
      :unnarrowed t)
     ("h" "home" plain "%?"
      :if-new (file+head "home/%<%Y%m%d%H%M%S>-${slug}.org" "#+title: ${title}\n#+date: %U\n")
      :unnarrowed t)
     ("P" "Home project" plain "* Goals\n\n%?\n\n* Tasks\n\n** TODO Add initial tasks\n\n* Dates\n\n"
      :if-new (file+head "home/projects/${slug}.org" "#+title: ${title}\n#+category: ${title}\n#+filetags: :Project:#home:\n")
      :unnarrowed t)
     )
   )
  :bind (("C-c n l" . org-roam-buffer-toggle)
         ("C-c n f" . org-roam-node-find)
         ("C-c n i" . org-roam-node-insert)
         ("C-c n I" . org-roam-node-insert-immediate)
         ("C-c n t" . (lambda () "Populate inbox"
			(interactive)
			(org-roam-capture nil "i")))
         ("C-c n T" . org-roam-dailies-capture-today)
         :map org-mode-map
         ("C-M-i" . completion-at-point))
  ;; "C-c n d d" goes to today; Y/T capture yesterday/tomorrow.
  :bind-keymap
  ("C-c n d" . org-roam-dailies-map)
  :config

  (require 'org-roam-dailies) ;; Ensure the keymap is available
  (org-roam-db-autosync-mode)

  (defun my/org-roam-copy-todo-to-today ()
    (interactive)
    (let ((org-refile-keep t) ;; Set this to nil to delete the original!
          (org-roam-dailies-capture-templates
           '(("t" "tasks" entry "%?"
              :if-new (file+head+olp "%<%Y-%m-%d>.org" "#+title: %<%Y-%m-%d>\n" ("Tasks")))))
          (org-after-refile-insert-hook #'save-buffer)
          today-file
          pos)
      (save-window-excursion
	(org-roam-dailies--capture (current-time) t)
	(setq today-file (buffer-file-name))
	(setq pos (point)))

      ;; Only refile if the target file is different than the current file
      (unless (equal (file-truename today-file)
                     (file-truename (buffer-file-name)))
	(org-refile nil nil (list "Tasks" today-file nil pos)))))

  (defun my/org-roam-copy-done-to-today ()
    (when (equal org-state "DONE")
      (my/org-roam-copy-todo-to-today)))
  (add-hook 'org-after-todo-state-change-hook #'my/org-roam-copy-done-to-today))

(use-package org-roam-ui
  :after org-roam
  :commands org-roam-ui-mode
  ;;         normally we'd recommend hooking orui after org-roam, but since org-roam does not have
  ;;         a hookable mode anymore, you're advised to pick something yourself
  ;;         if you don't care about startup time, use
  ;;  :hook (after-init . org-roam-ui-mode)
  :config
  (setq org-roam-ui-sync-theme t
        org-roam-ui-follow t
        org-roam-ui-update-on-save t
        org-roam-ui-open-on-start t))

;;;; Org-rich-yank
;; copy and paste with style
(use-package org-rich-yank
  :after org
  :demand t
  :bind (:map org-mode-map
              ("C-M-y" . org-rich-yank)))

;;;; Zotero
;; Follow http://www.mkbehr.com/posts/a-research-workflow-with-zotero-and-org-mode/
(use-package zotxt
  :defer t)

;;; Local settings

;; Mail setup kept out of the repository.
(let ((email-el (locate-user-emacs-file "local/email.el")))
  (when (file-exists-p email-el)
    (load email-el nil 'nomessage)))

(provide 'init)
;;; init.el ends here
