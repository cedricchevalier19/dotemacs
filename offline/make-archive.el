;;; make-archive.el --- Build a local package archive from elpa/  -*- lexical-binding: t -*-

;;; Commentary:

;; Usage (pack.sh runs it):
;;   emacs --batch --init-directory CONFIG -l make-archive.el OUTDIR
;;
;; Every package installed in CONFIG/elpa becomes NAME-VERSION.tar in OUTDIR,
;; and OUTDIR/archive-contents lists them, so OUTDIR works as a package
;; archive.  Only sources go in: package.el byte-compiles them on the target,
;; for whatever Emacs version runs there.

;;; Code:

(require 'package)
(package-initialize)

(defconst make-archive-out
  (file-name-as-directory (expand-file-name (car command-line-args-left)))
  "Directory receiving the archive.")

(defconst make-archive-skip
  (rx (or ".elc" ".eln" ".so" ".dylib" ".dll" "-autoloads.el" "~") eos)
  "Built or generated files, which the target rebuilds.")

(defconst make-archive-owner-flags
  (if (string-match-p "bsdtar" (car (process-lines "tar" "--version")))
      '("--uid" "0" "--gid" "0" "--uname" "root" "--gname" "root")
    '("--owner=0" "--group=0" "--numeric-owner"))
  "Flags storing files as owned by root, for bsdtar (macOS) or GNU tar.")

(defun make-archive--copy (from to)
  "Copy directory FROM to TO, without the files matching `make-archive-skip'."
  (make-directory to t)
  (dolist (file (directory-files from t directory-files-no-dot-files-regexp))
    (let ((dest (expand-file-name (file-name-nondirectory file) to)))
      (cond ((file-directory-p file) (make-archive--copy file dest))
            ((string-match-p make-archive-skip file))
            (t (copy-file file dest t))))))

(defun make-archive--package (desc staging)
  "Write DESC's package as a tar file, staging it in STAGING.
Return its archive-contents entry."
  (let* ((name (package-desc-name desc))
         (version (package-version-join (package-desc-version desc)))
         (full (format "%s-%s" name version)))
    (make-archive--copy (package-desc-dir desc) (expand-file-name full staging))
    ;; Plain ustar, owned by 0 and without macOS metadata: package.el reads
    ;; tar files with tar-mode, which does not know pax extended headers,
    ;; and ustar cannot store large (e.g. domain account) user ids.
    (let ((process-environment (cons "COPYFILE_DISABLE=1" process-environment)))
      (with-temp-buffer
        (unless (and (eq 0 (apply #'call-process "tar" nil t nil
                                  `("--format=ustar" ,@make-archive-owner-flags
                                    "-cf" ,(expand-file-name (concat full ".tar")
                                                             make-archive-out)
                                    "-C" ,staging ,full)))
                     ;; bsdtar skips files it cannot store and still exits 0.
                     (= (buffer-size) 0))
          (error "Cannot create %s.tar: %s" full (buffer-string)))))
    (cons name (vector (package-desc-version desc)
                       (package-desc-reqs desc)
                       (package-desc-summary desc)
                       'tar
                       (package-desc-extras desc)))))

;; Emacs 29 needs some packages that newer versions have built in, so the
;; packing computer never installed them: they are downloaded instead.
(defconst make-archive-emacs29-packages
  '(which-key editorconfig peg
    ;; Newer than Emacs 29's built-in versions (Org also newer than
    ;; Emacs 30's); eglot brings eldoc, flymake, jsonrpc, xref and refactor.
    org eglot)
  "Packages Emacs 29 installs that are built into Emacs 30 and later.
Their dependencies that are not installed here are downloaded too.")

(defun make-archive--emacs29-closure ()
  "Return `make-archive-emacs29-packages' and their dependencies.
Packages installed here are left out: they are packed already."
  (let ((todo make-archive-emacs29-packages) (seen nil))
    (while todo
      (let ((name (pop todo)))
        (unless (or (eq name 'emacs) (memq name seen) (assq name package-alist))
          (push name seen)
          (let ((desc (cadr (assq name package-archive-contents))))
            (dolist (req (and desc (package-desc-reqs desc)))
              (push (car req) todo))))))
    (nreverse seen)))

(defun make-archive--download (name)
  "Download package NAME from the archives into the output directory.
Return its archive-contents entry."
  (let* ((desc (or (cadr (assq name package-archive-contents))
                   (error "Package %s is in no archive" name)))
         (file (concat (package-desc-full-name desc) (package-desc-suffix desc))))
    (url-copy-file (concat (package-archive-base desc) file)
                   (expand-file-name file make-archive-out) t)
    (cons name (vector (package-desc-version desc)
                       (package-desc-reqs desc)
                       (package-desc-summary desc)
                       (package-desc-kind desc)
                       (package-desc-extras desc)))))

(let ((staging (make-temp-file "make-archive" t))
      (entries nil))
  (make-directory make-archive-out t)
  (unwind-protect
      (dolist (pkg package-alist)
        ;; The first description is the version in use.
        (push (make-archive--package (cadr pkg) staging) entries))
    (delete-directory staging t))
  ;; The same archives as init.el.
  (setq package-archives '(("gnu" . "https://elpa.gnu.org/packages/")
                           ("nongnu" . "https://elpa.nongnu.org/nongnu/")
                           ("melpa" . "https://melpa.org/packages/")))
  (message "Downloading the packages Emacs 29 and 30 need...")
  (condition-case err
      (let ((extra nil))
        (package-refresh-contents)
        (dolist (name (make-archive--emacs29-closure))
          (push (make-archive--download name) extra))
        (message "Downloaded %d packages for Emacs 29 and 30" (length extra))
        (setq entries (nconc extra entries)))
    (error
     (message "Cannot download them (%s): the bundle needs Emacs 31"
              (error-message-string err))))
  (with-temp-file (expand-file-name "archive-contents" make-archive-out)
    (let ((print-length nil) (print-level nil))
      (prin1 (cons 1 (sort entries (lambda (a b) (string< (car a) (car b)))))
             (current-buffer))))
  (message "Packed %d packages into %s" (length entries) make-archive-out))

;;; make-archive.el ends here
