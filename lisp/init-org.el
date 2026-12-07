;;; init-org.el --- Org part of my Emacs configuration  -*- lexical-binding: t -*-

;;; Commentary:

;; Loaded from init.el with (require 'init-org), at the place the Org
;; section used to be, so everything defined before it is available: the
;; org file paths and `my/plantuml-jar' (init.el, Customization), and
;; use-package.  Sections are outline headings, as in init.el.

;;; Code:

(eval-when-compile (require 'use-package))

;; Defined in init.el (Customization), before this file is loaded.
(defvar org-inbox-file)
(defvar org-bibfile)
(defvar my/plantuml-jar)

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

  (org-capture-templates
   `(("i" "Inbox" entry (file ,org-inbox-file)
      "* %?\n:PROPERTIES:\n:CREATED: %U\n:END:\n\n%i\n\nFrom: %a"
      :empty-lines 1)))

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
        org-archive-location "%s_archive::datetree/"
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
                    (list org-directory)))
  (setq org-agenda-skip-unavailable-files t)
  (org-super-agenda-mode))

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
  ;; Babel runs the command through a shell, which searches PATH and not
  ;; `exec-path' (where ~/opt/lsp-tools/bin is): give it the full path.
  (when-let* ((plantuml (executable-find "plantuml")))
    (setq org-plantuml-exec-mode 'plantuml
          org-plantuml-executable-path plantuml)))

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

;;;;; Org-modern
(use-package org-modern
  :hook (org-mode . org-modern-mode)
  :config
  (when (find-font (font-spec :family "JuliaMono"))
    (set-face-attribute 'org-modern-symbol nil :family "JuliaMono")))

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
  :if (file-exists-p org-bibfile)
  :bind (("C-c n o" . citar-open)
         ;; "C-c r" stays `org-refile'; in Org, C-c C-x @ also inserts
         ;; citations through citar.
         ("C-c n c" . citar-insert-citation)
         :map minibuffer-local-map
         ("M-b" . citar-insert-preset))
  :custom
  (org-cite-global-bibliography (list org-bibfile))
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

;; Citations in Typst files: C-c n c inserts @key, and the bibliography
;; comes from the document's #bibliography(...).
(use-package citar-typst
  :after citar
  :config
  (citar-typst-mode)
  ;; citar-typst (20260301) mixes up two functions: its citation-at-point
  ;; returns (KEY . BOUNDS), which citar expects from key-at-point, and its
  ;; key-at-point returns a bare key. Citar actions on the citation under
  ;; the cursor (citar-dwim, Embark) failed in Typst files.
  (defun my/citar-typst-citation-at-point ()
    "Return the Typst citation at point as (KEYS . BOUNDS), as citar expects."
    (when-let* ((found (citar-typst-citation-at-point)))
      (cons (list (car found)) (cdr found))))
  (let ((fns (alist-get '(typst-ts-mode) citar-major-mode-functions
                        nil nil #'equal)))
    ;; Entries in front take precedence; the package's list stays untouched.
    (setf (alist-get '(typst-ts-mode) citar-major-mode-functions
                     nil nil #'equal)
          (append '((key-at-point . citar-typst-citation-at-point)
                    (citation-at-point . my/citar-typst-citation-at-point))
                  fns))))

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

(provide 'init-org)
;;; init-org.el ends here
