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

(let ((staging (make-temp-file "make-archive" t))
      (entries nil))
  (make-directory make-archive-out t)
  (unwind-protect
      (dolist (pkg package-alist)
        ;; The first description is the version in use.
        (push (make-archive--package (cadr pkg) staging) entries))
    (delete-directory staging t))
  (with-temp-file (expand-file-name "archive-contents" make-archive-out)
    (let ((print-length nil) (print-level nil))
      (prin1 (cons 1 (sort entries (lambda (a b) (string< (car a) (car b)))))
             (current-buffer))))
  (message "Packed %d packages into %s" (length entries) make-archive-out))

;;; make-archive.el ends here
