#!/usr/bin/env bash
# Install an offline bundle made by pack.sh. Needs no internet access.
#
# Usage: dotemacs/offline/install.sh [--force] [TARGET]
#   TARGET   where the configuration goes (default: ~/.emacs.d)
#   --force  move an existing TARGET aside (TARGET.bak-DATE) instead of stopping
set -euo pipefail

src=$(cd "$(dirname "$0")/.." && pwd)
target="$HOME/.emacs.d"
force=0

while [ $# -gt 0 ]; do
    case $1 in
        --force) force=1 ;;
        -h|--help) sed -n '2,7p' "$0"; exit 0 ;;
        -*) echo "Unknown option: $1" >&2; exit 2 ;;
        *) target=$1 ;;
    esac
    shift
done

if ! command -v emacs >/dev/null; then
    echo "Emacs is not installed (or not on PATH)." >&2
    exit 1
fi
if [ ! -f "$src/offline-packages/archive-contents" ]; then
    echo "$src is not an offline bundle (no offline-packages/)." >&2
    exit 1
fi
major=$(emacs --batch --eval '(princ emacs-major-version)')
if [ "$major" -lt 29 ]; then
    echo "Emacs $major is too old: this configuration needs Emacs 29 or later." >&2
    exit 1
fi
# Emacs 29 needs packages that newer versions have built in: pack.sh
# downloads them, unless it could not reach the archives.
if [ "$major" -lt 30 ] && ! grep -q '(which-key ' "$src/offline-packages/archive-contents"; then
    echo "This bundle lacks the packages Emacs 29 needs: use Emacs 30 or later, or pack it again with internet access." >&2
    exit 1
fi
# Emacs 30's Org is older than orgit needs; the bundle carries a newer one
# when it was packed on Emacs 31 with internet access, or on Emacs 30.
if [ "$major" -lt 31 ] && ! grep -q '(org ' "$src/offline-packages/archive-contents"; then
    echo "This bundle has no Org package, which Emacs $major needs: use Emacs 31 or later, or pack it again with internet access." >&2
    exit 1
fi

mkdir -p "$(dirname "$target")"
target=$(cd "$(dirname "$target")" && pwd)/$(basename "$target")

if [ "$target" != "$src" ]; then
    if [ -e "$target" ] && [ -n "$(ls -A "$target" 2>/dev/null)" ]; then
        if [ $force = 0 ]; then
            echo "$target already exists. Rerun with --force to move it aside, or give another TARGET." >&2
            exit 1
        fi
        backup="$target.bak-$(date +%Y%m%d%H%M%S)"
        mv "$target" "$backup"
        echo "Moved the existing $target to $backup"
    fi
    mkdir -p "$target"
    cp -R "$src/." "$target/"
    echo "Copied the configuration to $target"
fi

if [ -d "$target/offline-fonts" ]; then
    case $(uname) in
        Darwin) font_dir="$HOME/Library/Fonts" ;;
        *) font_dir="${XDG_DATA_HOME:-$HOME/.local/share}/fonts" ;;
    esac
    mkdir -p "$font_dir"
    for f in "$target"/offline-fonts/*; do
        [ -e "$font_dir/$(basename "$f")" ] || cp "$f" "$font_dir/"
    done
    command -v fc-cache >/dev/null && fc-cache -f "$font_dir" >/dev/null 2>&1 || true
    echo "Installed fonts in $font_dir"
fi

echo "Installing packages from the bundle (this compiles them, it takes a few minutes)..."
log="$target/offline-install.log"
if ! emacs --batch --init-directory "$target" -l "$target/init.el" >"$log" 2>&1; then
    echo "Package installation failed, see $log" >&2
    tail -20 "$log" >&2
    exit 1
fi
if ! { command -v pkg-config >/dev/null && pkg-config --exists enchant-2; }; then
    echo "Note: enchant is not installed, so spell checking (jinx) stays off."
fi

echo
echo "Done."
if [ "$target" = "$HOME/.emacs.d" ]; then
    echo "Start Emacs as usual."
else
    echo "Start Emacs with: emacs --init-directory $target"
fi
