#!/usr/bin/env bash
#
# Installs the language servers used with eglot into $LSP_ROOT_TOOLS/bin
# (default ~/opt/lsp-tools/bin), which init.el adds to `exec-path'.
#
# Servers: marksman (Markdown), shellcheck (used by bash-language-server),
# clangd (C/C++), docker-langserver, bash-language-server and
# cmake-language-server.  rust-analyzer comes from rustup, as described in
# the Rust section of init.el.
#
# A server already found on PATH is skipped, so re-running the script is
# cheap and never shadows a system install.
#
# Supported platforms:
#   - macOS arm64 and x86_64: marksman and shellcheck are downloaded from
#     their GitHub releases; clangd comes from Homebrew (`brew install llvm`).
#   - Linux x86_64 and aarch64: marksman and shellcheck are downloaded;
#     clangd is downloaded on x86_64 only (on aarch64, install it with the
#     system package manager, e.g. `apt install clangd`).
#
# Prerequisites: curl, tar with xz support, unzip (Linux clangd), npm (for
# docker-langserver and bash-language-server), and uv or pipx for
# cmake-language-server (falls back to a venv made with python3.8-3.13).
#
# Environment:
#   LSP_ROOT_TOOLS     install root (default ~/opt/lsp-tools)
#   MARKSMAN_RELEASE   SHELLCHECK_RELEASE   CLANGD_RELEASE   override versions

set -euo pipefail

LSP_ROOT_TOOLS="${LSP_ROOT_TOOLS:-$HOME/opt/lsp-tools}"
BIN="$LSP_ROOT_TOOLS/bin"

MARKSMAN_RELEASE="${MARKSMAN_RELEASE:-2026-02-08}"
SHELLCHECK_RELEASE="${SHELLCHECK_RELEASE:-v0.12.0}"
CLANGD_RELEASE="${CLANGD_RELEASE:-23.1.0}"

OS="$(uname -s)"
ARCH="$(uname -m)"
case "$ARCH" in
    arm64 | aarch64) ARCH=aarch64 ;;
    x86_64 | amd64) ARCH=x86_64 ;;
esac

mkdir -p "$BIN"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

INSTALLED=""
SKIPPED=""
FAILED=""

log() { printf '==> %s\n' "$*"; }
die() { printf 'error: %s\n' "$*" >&2; exit 1; }

# download URL DEST: fetch into the work dir, move into place only on success.
download() {
    local tmp
    tmp="$(mktemp "$WORK/dl.XXXXXX")"
    curl -fsSL -o "$tmp" "$1"
    mv "$tmp" "$2"
}

# replace_dir SRC DEST: atomically-ish swap a freshly extracted directory in.
replace_dir() {
    rm -rf "$2"
    mv "$1" "$2"
}

install_marksman() {
    local asset
    case "$OS-$ARCH" in
        Darwin-*) asset=marksman-macos ;;
        Linux-x86_64) asset=marksman-linux-x64 ;;
        Linux-aarch64) asset=marksman-linux-arm64 ;;
        *) die "no marksman build for $OS $ARCH" ;;
    esac
    download "https://github.com/artempyanykh/marksman/releases/download/$MARKSMAN_RELEASE/$asset" "$WORK/marksman"
    chmod +x "$WORK/marksman"
    mv "$WORK/marksman" "$BIN/marksman"
}

install_shellcheck() {
    local platform
    case "$OS" in
        Darwin) platform=darwin ;;
        Linux) platform=linux ;;
        *) die "no shellcheck build for $OS" ;;
    esac
    download "https://github.com/koalaman/shellcheck/releases/download/$SHELLCHECK_RELEASE/shellcheck-$SHELLCHECK_RELEASE.$platform.$ARCH.tar.xz" "$WORK/shellcheck.tar.xz"
    mkdir -p "$WORK/shellcheck"
    tar -xJ -f "$WORK/shellcheck.tar.xz" -C "$WORK/shellcheck" --strip-components=1
    replace_dir "$WORK/shellcheck" "$LSP_ROOT_TOOLS/shellcheck"
    ln -sf ../shellcheck/shellcheck "$BIN/shellcheck"
}

install_clangd() {
    if [ "$OS" = Darwin ]; then
        command -v brew >/dev/null || die "clangd on macOS needs Homebrew (brew install llvm)"
        brew install llvm
        ln -sf "$(brew --prefix llvm)/bin/clangd" "$BIN/clangd"
    elif [ "$OS-$ARCH" = Linux-x86_64 ]; then
        command -v unzip >/dev/null || die "unzip is required to install clangd"
        download "https://github.com/clangd/clangd/releases/download/$CLANGD_RELEASE/clangd-linux-$CLANGD_RELEASE.zip" "$WORK/clangd.zip"
        unzip -q "$WORK/clangd.zip" -d "$WORK/clangd-unzip"
        replace_dir "$WORK/clangd-unzip/clangd_$CLANGD_RELEASE" "$LSP_ROOT_TOOLS/clangd"
        ln -sf ../clangd/bin/clangd "$BIN/clangd"
    else
        die "no clangd build for $OS $ARCH: install it with the system package manager"
    fi
}

# npm_server PACKAGE COMMAND: link the command from node_modules/.bin, which
# npm keeps pointing at the package's current entry point.
npm_server() {
    command -v npm >/dev/null || die "npm is required for $1"
    npm install --prefix "$LSP_ROOT_TOOLS" --no-fund --no-audit "$1@latest"
    [ -x "$LSP_ROOT_TOOLS/node_modules/.bin/$2" ] || die "$1 did not provide $2"
    ln -sf "../node_modules/.bin/$2" "$BIN/$2"
}

install_docker_langserver() { npm_server dockerfile-language-server-nodejs docker-langserver; }
install_bash_language_server() { npm_server bash-language-server bash-language-server; }

# cmake-language-server 0.1.11 supports Python 3.8 to 3.13 only, and breaks
# with pygls 2 (it imports pygls.server.LanguageServer), so pygls is pinned.
find_python() {
    local v
    for v in 3.13 3.12 3.11 3.10 3.9 3.8; do
        if command -v "python$v" >/dev/null; then
            echo "python$v"
            return
        fi
    done
    return 1
}

install_cmake_language_server() {
    if command -v uv >/dev/null; then
        UV_TOOL_DIR="$LSP_ROOT_TOOLS/uv-tools" UV_TOOL_BIN_DIR="$BIN" \
            uv tool install --force --python '>=3.8,<3.14' --with 'pygls<2' cmake-language-server
    elif command -v pipx >/dev/null && find_python >/dev/null; then
        PIPX_HOME="$LSP_ROOT_TOOLS/pipx" PIPX_BIN_DIR="$BIN" \
            pipx install --force --python "$(find_python)" --pip-args 'pygls<2' cmake-language-server
    else
        local python
        python="$(find_python)" || die "cmake-language-server needs uv, or python3.8-3.13"
        rm -rf "$LSP_ROOT_TOOLS/venv"
        "$python" -m venv "$LSP_ROOT_TOOLS/venv"
        PIP_DISABLE_PIP_VERSION_CHECK=1 "$LSP_ROOT_TOOLS/venv/bin/pip" install --quiet cmake-language-server 'pygls<2'
        ln -sf ../venv/bin/cmake-language-server "$BIN/cmake-language-server"
    fi
}

# run COMMAND INSTALLER: skip COMMAND if it is on PATH or already installed,
# otherwise run INSTALLER in a subshell so one failure does not stop the rest.
run() {
    local cmd="$1" installer="$2" found rc
    found="$(PATH="$BIN:$PATH" command -v "$cmd" || true)"
    if [ -n "$found" ] && [ -x "$found" ]; then
        log "$cmd: already available at $found, skipping"
        SKIPPED="$SKIPPED $cmd"
        return
    fi
    log "$cmd: installing"
    set +e
    ( set -e; "$installer" )
    rc=$?
    set -e
    if [ "$rc" -eq 0 ]; then
        INSTALLED="$INSTALLED $cmd"
    else
        printf 'error: installing %s failed\n' "$cmd" >&2
        FAILED="$FAILED $cmd"
    fi
}

command -v curl >/dev/null || die "curl is required"

run marksman install_marksman
run shellcheck install_shellcheck
run clangd install_clangd
run docker-langserver install_docker_langserver
run bash-language-server install_bash_language_server
run cmake-language-server install_cmake_language_server

echo
echo "Install root: $LSP_ROOT_TOOLS"
echo "Installed:${INSTALLED:- none}"
echo "Skipped:  ${SKIPPED:- none}"
echo "Failed:   ${FAILED:- none}"
[ -z "$FAILED" ]
