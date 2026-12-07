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

;; Parts of the configuration in their own files (lisp/init-*.el).
(add-to-list 'load-path (locate-user-emacs-file "lisp"))

;;;; Package management

(require 'package)
;; An offline bundle (see offline/README.md) ships its packages as a local
;; archive: when it is there, install only from it and never go online.
(defconst my/offline-archive (locate-user-emacs-file "offline-packages/")
  "Local package archive shipped with an offline bundle.")
(if (file-exists-p (expand-file-name "archive-contents" my/offline-archive))
    (setq package-archives `(("offline" . ,my/offline-archive))
          ;; The bundle carries no signatures.
          package-check-signature nil)
  (add-to-list 'package-archives '("gnu"   . "https://elpa.gnu.org/packages/"))
  (add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/")))
(package-initialize)

;; Emacs 29 and 30 ship Org 9.6 and 9.7, older than packages here need
;; (orgit requires 9.8). Install the current Org first, before anything
;; loads the built-in one: otherwise the new Org is compiled against the
;; old and warns of a version mismatch at every start. Compat goes first:
;; the new Org loads Emacs 30's built-in one, which then fails to reload
;; when Compat 31 (needed by magit and others) is installed.
(unless (package-installed-p 'org '(9 8))
  (unless package-archive-contents
    (package-refresh-contents))
  (dolist (name '(compat org))
    (let ((desc (cadr (assq name package-archive-contents))))
      (when desc (package-install desc)))))

(unless (package-installed-p 'use-package)
  (package-refresh-contents)
  (package-install 'use-package))
(eval-and-compile
  (require 'use-package)
  (setq use-package-always-ensure t
        use-package-expand-minimally t))

(use-package bind-key)

;;;; Customization

;; Org files live directly in `org-directory', without subfolders.
(defconst org-directory "~/org/"
  "Directory holding the org files.")
(defconst org-inbox-file (expand-file-name "Inbox.org" org-directory)
  "New stuff collected in this file.")
(defconst org-icalendar-file (expand-file-name "calendar.org" org-directory)
  "Synchronize with office calendar.")
(defconst org-people-file (expand-file-name "people.org" org-directory)
  "Org-contacts for colleagues.")
(defconst org-friends-file (expand-file-name "friends.org" org-directory)
  "Org-contacts for friends.")
(defconst org-bibfile (expand-file-name "zotero.bib" org-directory)
  "Main bibfile.")

;; External tools live in different places on macOS (Homebrew) and Linux.
(defun my/first-existing-file (&rest files)
  "Return the first of FILES that exists, or the first one if none does."
  (or (seq-find #'file-exists-p (mapcar #'expand-file-name files))
      (car files)))

(defconst my/plantuml-jar
  (my/first-existing-file "/usr/share/plantuml/plantuml.jar"
                          "/opt/homebrew/opt/plantuml/libexec/plantuml.jar"
                          "/usr/local/opt/plantuml/libexec/plantuml.jar"
                          ;; Installed by lsp-servers.sh (also offline).
                          "~/opt/lsp-tools/plantuml/plantuml.jar")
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

;;;; Editing defaults
;; Built-in behavior that is off by default.

;; Typing over the selection replaces it.
(delete-selection-mode)
;; After a repeatable command, its last key repeats it without the prefix:
;; `C-x o o o', `C-x { { {', `M-g n n', `C-x u u'...
(repeat-mode)
;; Buffers follow their files when they change on disk (git checkouts,
;; formatters run outside Emacs); Dired buffers too.
(setq global-auto-revert-non-file-buffers t
      auto-revert-verbose nil)
(global-auto-revert-mode)
;; Reopen files where they were left.
(save-place-mode)
;; Undo and redo window-layout changes with `C-c <left>' and `C-c <right>'.
(winner-mode)
;; `M-o' instead of `C-x o' (`repeat-mode' makes `o' repeat it as well).
(keymap-global-set "M-o" #'other-window)
;; A right-click menu suited to the place clicked.
(context-menu-mode)
;; Smooth trackpad and mouse-wheel scrolling.
(pixel-scroll-precision-mode)

;; macOS with an AZERTY keyboard: the left Option key stays Meta, the right
;; one types what macOS puts on it (@ # { } [ ] | \ ~ and accents).
(when (eq system-type 'darwin)
  (setq mac-option-modifier 'meta
        mac-right-option-modifier 'none))

;; y/n instead of yes/no.
(setq use-short-answers t)
;; Keep what another application copied when killing text in Emacs, and do
;; not fill the kill ring with repeats.
(setq save-interprogram-paste-before-kill t
      kill-do-not-save-duplicates t)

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

;; TODO, FIXME, HACK... comments: highlighted in code and text buffers, with
;; `M-g t' / `M-g T' to go to the next / previous one and `M-s t' to list
;; them in the buffer.
(use-package hl-todo
  :hook (emacs-startup . global-hl-todo-mode)
  :bind (:map hl-todo-mode-map
              ("M-g t" . hl-todo-next)
              ("M-g T" . hl-todo-previous)
              ("M-s t" . hl-todo-occur)))

;; The same comments for the whole repository, in a section of
;; `magit-status' (found with ripgrep, or git grep without it).
(use-package magit-todos
  :after magit
  :config (magit-todos-mode))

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

;; GitHub Flavored Markdown (`gfm-mode', a variant of `markdown-mode') for
;; every file: task lists, tables and fenced code blocks are highlighted as
;; GitHub shows them, and the `markdown-mode' hooks (obsidian) still run.
(use-package markdown-mode
  :mode (("\\.markdown\\'" . gfm-mode)
         ("\\.md\\'" . gfm-mode))
  :custom (markdown-command "pandoc"))

;; A table of contents of the headings: `C-c C-x t' inserts it at point, or
;; updates it; saving the file updates a table already there.
(use-package markdown-toc
  :defer t
  :init
  (defun my/markdown-toc-refresh ()
    "Update the table of contents, if the buffer has one."
    (when (save-excursion
            (goto-char (point-min))
            (search-forward "<!-- markdown-toc start" nil t))
      (require 'markdown-toc)
      (markdown-toc-refresh-toc)))
  (defun my/markdown-toc-refresh-on-save ()
    "Update the table of contents, if the buffer has one, when saving."
    (add-hook 'before-save-hook #'my/markdown-toc-refresh nil t))
  (add-hook 'markdown-mode-hook #'my/markdown-toc-refresh-on-save)
  (with-eval-after-load 'markdown-mode
    (keymap-set markdown-mode-map "C-c C-x t"
                #'markdown-toc-generate-or-refresh-toc)))

;;;; Typst
;; Needs `typst' to compile. The tree-sitter grammar is built on first use
;; (Emacs asks first; needs git and a C compiler). M-x eglot starts the
;; tinymist language server, installed by lsp-servers.sh.
;; In a .typ buffer: C-c C-c compile, C-c C-p preview the PDF, C-c C-w
;; recompile on every save (watch).

(use-package typst-ts-mode
  :mode ("\\.typ\\'" . typst-ts-mode)
  :init
  ;; The fork typst-ts-mode is developed against (see
  ;; `typst-ts-mc-install-grammar').
  (with-eval-after-load 'treesit
    (add-to-list 'treesit-language-source-alist
                 '(typst "https://github.com/Ziqi-Yang/tree-sitter-typst")))
  :config
  ;; typst-ts-mode only checks for the grammar; this offers to build it
  ;; (see `treesit-auto-install-grammar').
  (if (fboundp 'treesit-ensure-installed)
      (treesit-ensure-installed 'typst)
    ;; Emacs 30 has no `treesit-ensure-installed'.
    (unless (or (treesit-language-available-p 'typst)
                (not (y-or-n-p "Build the tree-sitter grammar for Typst? ")))
      (treesit-install-language-grammar 'typst)))
  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs '(typst-ts-mode . ("tinymist")))))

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
;; Built in since Emacs 30, where it is not downloaded; Emacs 29 installs it
;; from GNU ELPA.
(use-package which-key
  :hook (after-init . which-key-mode))

;;;; Regular expressions
(use-package visual-regexp-steroids
  :commands vr/replace)

;;;; Casual
;; Needs Emacs 30 or later (`:if' would not stop use-package installing it).
(when (>= emacs-major-version 30)
  (use-package casual
    :defer t
    :init
    ;; The menus are autoloaded: bind them as soon as each mode's map exists.
    (with-eval-after-load 'dired
      (keymap-set dired-mode-map "C-o" #'casual-dired-tmenu)
      (keymap-set dired-mode-map "s" #'casual-dired-sort-by-tmenu))
    (with-eval-after-load 'org-agenda
      (keymap-set org-agenda-mode-map "C-o" #'casual-agenda-tmenu))))
(with-eval-after-load 'org-agenda
  (keymap-set org-agenda-mode-map "M-J" #'org-agenda-clock-goto))

;;;; Multiple-cursors
;; "C-c m" is taken by `consult-mode-command', which silently overrode the
;; old "C-c m c" binding; use the key suggested by multiple-cursors instead.
(use-package multiple-cursors
  :bind (("C-S-c C-S-c" . mc/edit-lines)))

;;;; Avy
;; Jump to any visible text: `C-:', type a few characters of the target,
;; then the letters shown on it.  In isearch, `C-:' jumps to a match.
(use-package avy
  :bind (("C-:" . avy-goto-char-timer)
         ("M-g w" . avy-goto-word-1)
         ("M-g l" . avy-goto-line)
         :map isearch-mode-map
         ("C-:" . avy-isearch)))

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

;; Edit grep results in place: `M-s r' (consult-ripgrep), `C-.' E
;; (embark-export) for a grep buffer, `C-c C-p' to edit it, `C-c C-c' to
;; write every change back to its file.
(use-package wgrep
  :defer t
  :custom
  (wgrep-auto-save-buffer t))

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

;; Comes with vertico. In file prompts, DEL deletes a whole directory and
;; typing `~/' or `/' after a path starts over from there.
(use-package vertico-directory
  :ensure nil
  :after vertico
  :bind (:map vertico-map
              ("RET" . vertico-directory-enter)
              ("DEL" . vertico-directory-delete-char)
              ("M-DEL" . vertico-directory-delete-word))
  :hook (rfn-eshadow-update-overlay . vertico-directory-tidy))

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
  ;; Emacs 29 has no `trusted-content' and checks every file.
  (when (boundp 'trusted-content)
    (add-to-list 'trusted-content (abbreviate-file-name user-emacs-directory)))
  ;; Let the byte-compile check find installed packages (it runs in a
  ;; separate Emacs that only sees the file's own directory by default).
  (setq elisp-flymake-byte-compile-load-path (cons "./" load-path)))

;;;; Jinx
;; https://github.com/minad/jinx

;; Jinx a just-in-time spell-checker.
;; It requires `enchant'.

;; On mac:
;;   brew install enchant

;; The module is compiled on first use, which needs a C compiler and the
;; enchant headers: without them (e.g. an offline machine), stay off instead
;; of failing at startup.
(defun my/jinx-maybe-enable ()
  "Turn on `global-jinx-mode' when its module is or can be built."
  (if (or (locate-library (concat "jinx-mod" module-file-suffix) t)
          (and module-file-suffix
               (seq-find #'executable-find '("gcc" "clang" "cc"))
               (executable-find "pkg-config")
               (eq 0 (call-process "pkg-config" nil nil nil
                                   "--exists" "enchant-2"))))
      (global-jinx-mode)
    (message "jinx: enchant or a C compiler is missing, spell checking is off")))

(use-package jinx
  :hook (emacs-startup . my/jinx-maybe-enable)
  :bind (("M-$" . jinx-correct)
         ("C-M-$" . jinx-languages))
  :config
  ;; Show jinx suggestions in a grid.
  (require 'vertico-multiform)
  (add-to-list 'vertico-multiform-categories
               '(jinx grid (vertico-grid-annotate . 20)))
  (vertico-multiform-mode 1))

;;; Org
;; In lisp/init-org.el.
(require 'init-org)

;;; Local settings

;; Mail setup kept out of the repository.
(let ((email-el (locate-user-emacs-file "local/email.el")))
  (when (file-exists-p email-el)
    (load email-el nil 'nomessage)))

(provide 'init)
;;; init.el ends here
