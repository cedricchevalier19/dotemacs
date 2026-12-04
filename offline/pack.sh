#!/usr/bin/env bash
# Pack this Emacs configuration, its packages and fonts into one archive that
# installs without internet access. See offline/README.md.
#
# Usage: offline/pack.sh [-o FILE.tar.gz] [--with-local] [--no-fonts]
set -euo pipefail

repo=$(cd "$(dirname "$0")/.." && pwd)
out="$PWD/dotemacs-offline-$(date +%Y%m%d).tar.gz"
with_local=0
fonts=1

while [ $# -gt 0 ]; do
    case $1 in
        -o) out=$2; shift ;;
        --with-local) with_local=1 ;;
        --no-fonts) fonts=0 ;;
        -h|--help) sed -n '2,6p' "$0"; exit 0 ;;
        *) echo "Unknown option: $1" >&2; exit 2 ;;
    esac
    shift
done
case $out in /*) ;; *) out="$PWD/$out" ;; esac

if [ ! -d "$repo/elpa" ]; then
    echo "No elpa/ in $repo: start Emacs once so it installs the packages." >&2
    exit 1
fi

stage=$(mktemp -d)
trap 'rm -rf "$stage"' EXIT
root="$stage/dotemacs"
mkdir -p "$root"

echo "Copying the configuration..."
(cd "$repo" && git ls-files -z | xargs -0 tar -cf - | tar -xf - -C "$root")

if [ $with_local = 1 ] && [ -d "$repo/local" ]; then
    echo "Copying local/ (custom settings, mail setup)..."
    mkdir -p "$root/local"
    (cd "$repo/local" && find . -type f ! -name '*~' -print0 | xargs -0 tar -cf - | tar -xf - -C "$root/local")
fi

echo "Building the package archive..."
emacs --batch --init-directory "$repo" -l "$repo/offline/make-archive.el" \
      "$root/offline-packages" 2>&1 | grep -v -e '^Loading' -e 'cannot be used, using' || true
[ -f "$root/offline-packages/archive-contents" ] || { echo "Package archive failed." >&2; exit 1; }

if [ $fonts = 1 ]; then
    echo "Copying fonts..."
    mkdir -p "$root/offline-fonts"
    font_dirs=("$HOME/Library/Fonts" /Library/Fonts "${XDG_DATA_HOME:-$HOME/.local/share}/fonts" "$HOME/.fonts")
    # Default and variable-pitch font, all weights.
    find "${font_dirs[@]}" -maxdepth 2 -name 'JuliaMono*.ttf' -exec cp {} "$root/offline-fonts/" \; 2>/dev/null || true
    # One Nerd Font for the icons (nerd-icons), the first found.
    for f in SymbolsNerdFontMono-Regular.ttf FiraCodeNerdFontMono-Regular.ttf CousineNerdFontMono-Regular.ttf; do
        found=$(find "${font_dirs[@]}" -maxdepth 2 -name "$f" 2>/dev/null | head -1 || true)
        if [ -n "$found" ]; then cp "$found" "$root/offline-fonts/"; break; fi
    done
    [ -n "$(ls -A "$root/offline-fonts")" ] || rmdir "$root/offline-fonts"
fi

cat > "$root/BUNDLE-INFO" <<EOF
Packed: $(date '+%Y-%m-%d %H:%M')
Emacs: $(emacs --version | head -1)
Commit: $(git -C "$repo" describe --always --dirty)
Packages: $(find "$root/offline-packages" -name '*.tar' | wc -l | tr -d ' ')
Fonts: $(find "$root/offline-fonts" -type f 2>/dev/null | wc -l | tr -d ' ')
Local settings: $([ $with_local = 1 ] && echo included || echo not included)
EOF

COPYFILE_DISABLE=1 tar -czf "$out" -C "$stage" dotemacs
echo
cat "$root/BUNDLE-INFO"
echo "Bundle: $out ($(du -h "$out" | cut -f1))"
echo "On the other computer: tar -xzf $(basename "$out") && dotemacs/offline/install.sh"
