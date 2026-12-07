# Offline bundle

Takes this configuration to a computer without internet access: one archive
holds the configuration, every package and the fonts, and installs without
downloading anything.

## Pack (on a computer where the configuration works)

```bash
offline/pack.sh
```

This writes `dotemacs-offline-DATE.tar.gz` (about 40 MB) to the current
folder. Options:

- `-o FILE.tar.gz`: where to write the bundle.
- `--with-local`: also include `local/` (Customize settings and the mail
  setup). Not included by default, because it can hold private settings.
- `--no-fonts`: leave out the fonts.

What goes in:

- The files tracked by git, as they are in the working tree.
- `offline-packages/`: a package archive built from `elpa/`, as sources only,
  so the other computer compiles them for its own Emacs.
- `offline-fonts/`: JuliaMono and one Nerd Font (for the icons), taken from
  the fonts installed here.
- `BUNDLE-INFO`: date, Emacs version, commit and counts.

## Install (on the offline computer)

```bash
tar -xzf dotemacs-offline-DATE.tar.gz
dotemacs/offline/install.sh
```

The configuration goes to `~/.emacs.d`. If that folder already exists, the
script stops: add `--force` to move it aside (to `~/.emacs.d.bak-DATE`), or
give another folder, `dotemacs/offline/install.sh ~/dotemacs`, and start
Emacs with `emacs --init-directory ~/dotemacs`.

The script installs the fonts in `~/Library/Fonts` (macOS) or
`~/.local/share/fonts` (Linux), then installs and compiles the packages (under
a minute), with a log in `offline-install.log`.

When `offline-packages/` is next to `init.el`, Emacs installs packages only
from it and never contacts GNU ELPA or MELPA. Delete that folder to go back to
the online archives.

## Requirements and limits

- Emacs 29 or later on the offline computer. Emacs 29 needs packages that
  newer versions have built in (which-key, editorconfig, a newer Org and
  eglot...): `pack.sh` downloads them into the bundle, so pack with internet
  access. Emacs 30 needs the newer Org too. If it cannot reach the
  archives, the bundle needs Emacs 31, and `install.sh` says so on older
  versions. A much newer Emacs may need
  versions the bundle does not have.
- Spell checking (jinx) compiles a module on first start, which needs a C
  compiler and enchant. Without them it stays off.
- External programs are not included: ruff, pandoc, LaTeX. Install them
  separately; the configuration works without them.
- The language servers, shellcheck and PlantUML have their own archive: run
  `./lsp-servers.sh pack` here and `./lsp-servers.sh unpack FILE` on the
  offline computer (same OS and CPU, with node, python3, and Java for
  PlantUML; Graphviz for most diagram types).
- Tree-sitter grammars are not included.
