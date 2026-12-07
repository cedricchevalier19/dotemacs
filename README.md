# My Emacs configuration

Configuration for Emacs 31, built with `package.el` and `use-package`. It
also runs on Emacs 29 and 30, which miss a few newer features: minor-mode
names are not collapsed in the mode line, and Emacs 29 has no `casual` menus
(they need 30). On Emacs 29 and 30 the first start installs a newer Org
(orgit needs 9.8), and on Emacs 29 also eglot and which-key, which newer
versions have built in.

## Layout

- `early-init.el`: startup tuning (garbage collection, file-name handlers),
  frame settings, and native-compilation warnings.
- `init.el`: the configuration, except Org. Sections are outline headings
  (`;;;`, `;;;;`, ...): turn on `outline-minor-mode` to fold them, and use
  `consult-outline` or `consult-imenu` to jump between them.
- `lisp/init-org.el`: the Org configuration (agenda, capture, contacts,
  calendar, babel, LaTeX export...), loaded by `init.el` where its Org
  section was. The org file paths stay at the top of `init.el`.
- `local/`: machine-specific files that are not in git: `custom.el` (written
  by Customize) and an optional `email.el`.
- `lsp-servers.sh`: installs the language servers eglot uses, and
  PlantUML, into `~/opt/lsp-tools/bin` (set `LSP_ROOT_TOOLS` to change it),
  skipping any already on PATH. Runs on macOS and Linux; needs npm and
  python3, and Java (plus Graphviz for most diagrams) to run PlantUML.
  For a computer without internet access, `lsp-servers.sh pack` writes an
  archive (about 210 MB) with all of them, and `lsp-servers.sh unpack FILE`
  installs it there; both computers need the same OS and CPU, and the
  offline one needs node, python3 and Java.
  `lsp-servers.sh spack` installs the Spack environment in
  `spack-emacs-env/` instead and takes clangd, shellcheck (Linux), ruff,
  ripgrep, PlantUML (with its Java and Graphviz), node and Python from it;
  marksman and tinymist, which Spack does not package, are still downloaded.
- `spack-emacs-env/spack.yaml`: the Spack environment for the language
  servers and tools, and Emacs 30.2 itself (Cocoa GUI on macOS, in
  `<prefix>/Applications/Emacs.app`; terminal and natively compiled on
  Linux). Usable on its own with `spack -e spack-emacs-env install`. It
  builds LLVM and Rust from source, so the first install takes hours.
  `spack-emacs-env/check-linux.sh` checks in a container (Docker or Podman)
  that it concretizes on Linux, which cannot be checked from macOS.
- `ci/check.el`: loaded after `init.el` in batch mode, checks that the main
  modes are on and the main packages load. The "Emacs versions" GitHub
  workflow runs it, with the offline bundle, on Emacs 29.4, 30.2 and 31.1.
- `offline/`: packs the configuration with its packages and fonts into one
  archive for a computer without internet access (see `offline/README.md`).

Packages install themselves on first start.

## Inspired by

- https://github.com/caiohcs/my-emacs/
- https://github.com/jchaffin/.emacs.d
- http://pragmaticemacs.com
- https://protesilaos.com/dotemacs
- https://vincent.demeester.fr/articles/my_organizational_workflow.html
- https://gitlab.com/howardabrams/spacemacs.d/blob/master/elisp/boxes.el
- http://doc.norang.ca/org-mode.html

## Packages to look at

From https://github.com/jwiegley/dot-emacs/blob/master/init.org:

- https://github.com/sshaw/copy-as-format
- ediff and ediff-keep
- org-ql
- https://github.com/nobiot/org-remark
- https://orgmode.org/worg/org-contrib/gsoc2012/student-projects/org-sync/tutorial/index.html
- https://github.com/nobiot/org-transclusion
- ox-md
- org-config
- https://github.com/charignon/github-review
- https://github.com/wandersoncferreira/code-review
