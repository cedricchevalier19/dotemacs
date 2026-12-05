#!/usr/bin/env bash
#
# Installs the language servers used with eglot into $LSP_ROOT_TOOLS/bin
# (default ~/opt/lsp-tools/bin), which init.el adds to `exec-path'.
#
# Usage:
#   lsp-servers.sh                  install, downloading what is missing
#   lsp-servers.sh pack [-o FILE]   build an archive for a computer without
#                                   internet access (same OS and CPU)
#   lsp-servers.sh unpack FILE      install from that archive, offline
#   lsp-servers.sh spack            install the Spack environment in
#                                   spack-emacs-env/ and take what it
#                                   provides from there
#
# Servers: marksman (Markdown), shellcheck (used by bash-language-server),
# clangd (C/C++), tinymist (Typst), docker-langserver, bash-language-server and
# cmake-language-server.  rust-analyzer comes from rustup, as described in
# the Rust section of init.el.  Also plantuml (diagrams in plantuml-mode and
# Org babel): its jar, with a bin/plantuml wrapper.
#
# When installing, a server already found on PATH is skipped, so re-running
# the script is cheap and never shadows a system install.  `pack' ignores
# PATH and puts every server in the archive.
#
# Supported platforms:
#   - macOS arm64 and x86_64.
#   - Linux x86_64, and aarch64 except clangd (install it with the system
#     package manager, e.g. `apt install clangd').
# marksman, shellcheck, clangd, tinymist and plantuml are downloaded from
# their GitHub releases.
#
# With `spack', the environment described in spack-emacs-env/spack.yaml
# (next to this script, or $LSP_SPACK_ENV) is installed with `spack
# install', and its clangd, shellcheck, ruff and rg (ripgrep) are linked
# into the bin folder, replacing any on PATH.  Its node and Python run the
# npm servers and cmake-language-server, and bin/plantuml runs its PlantUML
# jar with its Java and Graphviz.  marksman and tinymist are still
# downloaded, as is shellcheck on macOS arm64 (Spack's package has no build
# for it).
#
# Prerequisites: curl, tar with xz support and unzip (to install or pack);
# npm (node when unpacking) for docker-langserver and bash-language-server;
# python3 (3.8 or later; uv or pipx are used when present) for
# cmake-language-server; Java (a JRE, 11 or later) to run plantuml, and
# Graphviz (dot) for most of its diagram types.
#
# Environment:
#   LSP_ROOT_TOOLS     install root (default ~/opt/lsp-tools)
#   SPACK              spack command for `spack' (default: spack on PATH)
#   LSP_SPACK_ENV      Spack environment folder (default: spack-emacs-env/
#                      next to this script)
#   MARKSMAN_RELEASE   SHELLCHECK_RELEASE   CLANGD_RELEASE   TINYMIST_RELEASE
#   PLANTUML_RELEASE   override versions

set -euo pipefail

LSP_ROOT_TOOLS="${LSP_ROOT_TOOLS:-$HOME/opt/lsp-tools}"

MARKSMAN_RELEASE="${MARKSMAN_RELEASE:-2026-02-08}"
SHELLCHECK_RELEASE="${SHELLCHECK_RELEASE:-v0.12.0}"
CLANGD_RELEASE="${CLANGD_RELEASE:-23.1.0}"
TINYMIST_RELEASE="${TINYMIST_RELEASE:-v0.15.14}"
PLANTUML_RELEASE="${PLANTUML_RELEASE:-v1.2026.10}"

# cmake-language-server 0.1.11 (its latest release) breaks with pygls 2: it
# imports pygls.server.LanguageServer, so pygls is pinned.  It also declares
# Requires-Python <3.14, but runs on 3.15: a Python in 3.8-3.13 is preferred
# when installed, otherwise python3 is used and pip told to ignore the cap.
CMAKE_LS_REQS="cmake-language-server pygls<2"
PIP_IGNORE_CAP="--ignore-requires-python"

OS="$(uname -s)"
ARCH="$(uname -m)"
case "$ARCH" in
    arm64 | aarch64) ARCH=aarch64 ;;
    x86_64 | amd64) ARCH=x86_64 ;;
esac
PLATFORM="$OS-$ARCH"

WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

PACK=0
# Set by `spack': commands linked from the Spack environment, and the node
# and python it provides.
SPACK_PROVIDED=""
SPACK_NODE=""
SPACK_PYTHON_BIN=""
INSTALLED=""
SKIPPED=""
FAILED=""

log() { printf '==> %s\n' "$*"; }
die() { printf 'error: %s\n' "$*" >&2; exit 1; }
usage() { sed -n '6,13p' "$0" | sed 's/^# \{0,1\}//'; }

# download URL DEST: fetch into the work dir, move into place only on success.
download() {
    local tmp
    tmp="$(mktemp "$WORK/dl.XXXXXX")"
    curl -fsSL -o "$tmp" "$1"
    mv "$tmp" "$2"
}

# replace_dir SRC DEST: swap a freshly extracted directory in.
replace_dir() {
    rm -rf "$2"
    mv "$1" "$2"
}

install_marksman() {
    local asset
    case "$PLATFORM" in
        Darwin-*) asset=marksman-macos ;;
        Linux-x86_64) asset=marksman-linux-x64 ;;
        Linux-aarch64) asset=marksman-linux-arm64 ;;
        *) die "no marksman build for $PLATFORM" ;;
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

# The macOS build is a universal binary that needs only system libraries.
install_clangd() {
    local asset
    case "$PLATFORM" in
        Darwin-*) asset=clangd-mac ;;
        Linux-x86_64) asset=clangd-linux ;;
        *) die "no clangd build for $PLATFORM: install it with the system package manager" ;;
    esac
    command -v unzip >/dev/null || die "unzip is required to install clangd"
    download "https://github.com/clangd/clangd/releases/download/$CLANGD_RELEASE/$asset-$CLANGD_RELEASE.zip" "$WORK/clangd.zip"
    unzip -q "$WORK/clangd.zip" -d "$WORK/clangd-unzip"
    replace_dir "$WORK/clangd-unzip/clangd_$CLANGD_RELEASE" "$LSP_ROOT_TOOLS/clangd"
    ln -sf ../clangd/bin/clangd "$BIN/clangd"
}

install_tinymist() {
    local asset
    case "$PLATFORM" in
        Darwin-aarch64) asset=tinymist-darwin-arm64 ;;
        Darwin-x86_64) asset=tinymist-darwin-x64 ;;
        Linux-x86_64) asset=tinymist-linux-x64 ;;
        Linux-aarch64) asset=tinymist-linux-arm64 ;;
        *) die "no tinymist build for $PLATFORM" ;;
    esac
    download "https://github.com/Myriad-Dreamin/tinymist/releases/download/$TINYMIST_RELEASE/$asset" "$WORK/tinymist"
    chmod +x "$WORK/tinymist"
    mv "$WORK/tinymist" "$BIN/tinymist"
}

# The jar runs anywhere with Java.  bin/plantuml finds it relative to
# itself, so it still works after `unpack' into another root.
install_plantuml() {
    local version="${PLANTUML_RELEASE#v}"
    download "https://github.com/plantuml/plantuml/releases/download/$PLANTUML_RELEASE/plantuml-$version.jar" "$WORK/plantuml.jar"
    chmod 644 "$WORK/plantuml.jar"
    mkdir -p "$LSP_ROOT_TOOLS/plantuml"
    mv "$WORK/plantuml.jar" "$LSP_ROOT_TOOLS/plantuml/plantuml.jar"
    rm -f "$BIN/plantuml"
    cat >"$BIN/plantuml" <<'EOF'
#!/bin/sh
# Installed by lsp-servers.sh: run the PlantUML jar next to this folder.
exec java -jar "$(cd "$(dirname "$0")/.." && pwd)/plantuml/plantuml.jar" "$@"
EOF
    chmod +x "$BIN/plantuml"
}

# npm_server PACKAGE COMMAND: link the command from node_modules/.bin, which
# npm keeps pointing at the package's current entry point.
npm_server() {
    command -v npm >/dev/null || die "npm is required for $1"
    npm install --prefix "$LSP_ROOT_TOOLS" --no-fund --no-audit "$1@latest"
    [ -x "$LSP_ROOT_TOOLS/node_modules/.bin/$2" ] || die "$1 did not provide $2"
    if [ -n "$SPACK_NODE" ]; then
        # The script's `#!/usr/bin/env node' would find whatever node is on
        # Emacs's PATH: run it with the Spack environment's node instead.
        rm -f "$BIN/$2"
        printf '#!/bin/sh\nexec "%s" "%s" "$@"\n' \
            "$SPACK_NODE" "$LSP_ROOT_TOOLS/node_modules/.bin/$2" >"$BIN/$2"
        chmod +x "$BIN/$2"
    else
        ln -sf "../node_modules/.bin/$2" "$BIN/$2"
    fi
}

install_docker_langserver() { npm_server dockerfile-language-server-nodejs docker-langserver; }
install_bash_language_server() { npm_server bash-language-server bash-language-server; }

find_python() {
    local v
    for v in 3.13 3.12 3.11 3.10 3.9 3.8; do
        if command -v "python$v" >/dev/null; then
            echo "python$v"
            return
        fi
    done
    command -v python3 >/dev/null || return 1
    echo python3
}

# cmake_venv [PIP-OPTIONS...]: install cmake-language-server into a venv.
cmake_venv() {
    local python
    python="${SPACK_PYTHON_BIN:-$(find_python)}" || die "cmake-language-server needs python3"
    rm -rf "$LSP_ROOT_TOOLS/venv"
    "$python" -m venv "$LSP_ROOT_TOOLS/venv"
    # shellcheck disable=SC2086 # CMAKE_LS_REQS is a list of requirements
    PIP_DISABLE_PIP_VERSION_CHECK=1 "$LSP_ROOT_TOOLS/venv/bin/pip" install --quiet $PIP_IGNORE_CAP "$@" $CMAKE_LS_REQS
    ln -sf ../venv/bin/cmake-language-server "$BIN/cmake-language-server"
}

# A venv cannot be moved, so `pack' stores wheels for Python 3.9 to 3.15
# and `unpack' builds the venv from them.  The wheels are pure Python.
cmake_wheels() {
    local v
    command -v python3 >/dev/null || die "python3 is required to download wheels"
    python3 -m venv "$WORK/pip"
    for v in 3.9 3.10 3.11 3.12 3.13 3.14 3.15; do
        # shellcheck disable=SC2086
        PIP_DISABLE_PIP_VERSION_CHECK=1 "$WORK/pip/bin/pip" download --quiet \
            --only-binary=:all: --python-version "$v" $PIP_IGNORE_CAP \
            --dest "$LSP_ROOT_TOOLS/wheels" $CMAKE_LS_REQS
    done
}

install_cmake_language_server() {
    if [ "$PACK" = 1 ]; then
        cmake_wheels
    elif [ -n "$SPACK_PYTHON_BIN" ]; then
        cmake_venv
    elif command -v uv >/dev/null; then
        UV_TOOL_DIR="$LSP_ROOT_TOOLS/uv-tools" UV_TOOL_BIN_DIR="$BIN" \
            uv tool install --force --python '>=3.8,<3.14' --with 'pygls<2' cmake-language-server
    elif command -v pipx >/dev/null && find_python >/dev/null; then
        PIPX_HOME="$LSP_ROOT_TOOLS/pipx" PIPX_BIN_DIR="$BIN" \
            pipx install --force --python "$(find_python)" --pip-args "$PIP_IGNORE_CAP pygls<2" cmake-language-server
    else
        cmake_venv
    fi
}

# step NAME FUNCTION: run FUNCTION in a subshell so one failure does not stop
# the rest, and record the outcome.
step() {
    local rc
    set +e
    ( set -e; "$2" )
    rc=$?
    set -e
    if [ "$rc" -eq 0 ]; then
        INSTALLED="$INSTALLED $1"
    else
        printf 'error: %s failed\n' "$1" >&2
        FAILED="$FAILED $1"
    fi
}

# run COMMAND INSTALLER: skip COMMAND if it is on PATH or already installed
# (when packing, only if already in the archive), otherwise install it.
run() {
    local cmd="$1" found
    case " $SPACK_PROVIDED " in *" $cmd "*) return ;; esac
    if [ "$PACK" = 1 ]; then
        found="$(PATH="$BIN" command -v "$cmd" || true)"
    else
        found="$(PATH="$BIN:$PATH" command -v "$cmd" || true)"
    fi
    if [ -n "$found" ] && [ -x "$found" ]; then
        log "$cmd: already available at $found, skipping"
        SKIPPED="$SKIPPED $cmd"
        return
    fi
    log "$cmd: installing"
    step "$cmd" "$2"
}

install_all() {
    command -v curl >/dev/null || die "curl is required"
    mkdir -p "$BIN"
    run marksman install_marksman
    run shellcheck install_shellcheck
    run clangd install_clangd
    run tinymist install_tinymist
    run plantuml install_plantuml
    run docker-langserver install_docker_langserver
    run bash-language-server install_bash_language_server
    run cmake-language-server install_cmake_language_server
}

summary() {
    echo
    echo "Install root: $LSP_ROOT_TOOLS"
    echo "Installed:${INSTALLED:- none}"
    echo "Skipped:  ${SKIPPED:- none}"
    echo "Failed:   ${FAILED:- none}"
    # Not for a Spack plantuml: its wrapper uses Spack's Java and dot.
    case " $SPACK_PROVIDED " in *" plantuml "*) return 0 ;; esac
    if [ "$PACK" != 1 ] && [ -x "$BIN/plantuml" ] && [ -f "$LSP_ROOT_TOOLS/plantuml/plantuml.jar" ]; then
        # `java' can exist and still not run: macOS ships a placeholder.
        java -version >/dev/null 2>&1 ||
            echo "Note: plantuml needs Java (a JRE, 11 or later), which does not run here."
        command -v dot >/dev/null ||
            echo "Note: most plantuml diagrams also need Graphviz (dot), not found on PATH."
    fi
}

pack() {
    local out stage
    out="$PWD/lsp-tools-offline-$PLATFORM-$(date +%Y%m%d).tar.gz"
    while [ $# -gt 0 ]; do
        case "$1" in
            -o) [ $# -ge 2 ] || die "-o needs a file name"; out="$2"; shift ;;
            *) die "unknown option for pack: $1" ;;
        esac
        shift
    done
    case "$out" in /*) ;; *) out="$PWD/$out" ;; esac

    PACK=1
    stage="$WORK/lsp-tools"
    LSP_ROOT_TOOLS="$stage"
    BIN="$stage/bin"
    install_all
    cp "$0" "$stage/lsp-servers.sh"
    cat >"$stage/ARCHIVE-INFO" <<EOF
Packed: $(date '+%Y-%m-%d %H:%M')
Platform: $PLATFORM
marksman: $MARKSMAN_RELEASE
shellcheck: $SHELLCHECK_RELEASE
clangd: $CLANGD_RELEASE
tinymist: $TINYMIST_RELEASE
plantuml: $PLANTUML_RELEASE
npm servers: $(cd "$stage" && npm ls --depth=0 2>/dev/null | sed -n '1!s/^[^ ]* //p' | tr '\n' ' ')
cmake-language-server: wheels for Python 3.9-3.15
Missing:${FAILED:- none}
EOF
    log "writing $out"
    COPYFILE_DISABLE=1 tar -czf "$out" -C "$WORK" lsp-tools
    summary
    echo
    cat "$stage/ARCHIVE-INFO"
    echo "Archive: $out ($(du -h "$out" | cut -f1))"
    echo "On the other computer: lsp-servers.sh unpack $(basename "$out")"
    echo "  (or: tar -xzf $(basename "$out") && lsp-tools/lsp-servers.sh unpack $(basename "$out"))"
    [ -z "$FAILED" ]
}

unpack_cmake() { cmake_venv --no-index --find-links "$LSP_ROOT_TOOLS/wheels"; }

unpack() {
    local archive="${1:-}" packed_for
    [ -n "$archive" ] || die "usage: lsp-servers.sh unpack FILE"
    [ -f "$archive" ] || die "$archive not found"
    packed_for="$(tar -xzOf "$archive" lsp-tools/ARCHIVE-INFO | sed -n 's/^Platform: //p')"
    [ -n "$packed_for" ] || die "$archive is not an archive made by lsp-servers.sh pack"
    [ "$packed_for" = "$PLATFORM" ] || die "$archive was packed for $packed_for, this computer is $PLATFORM"

    BIN="$LSP_ROOT_TOOLS/bin"
    mkdir -p "$LSP_ROOT_TOOLS"
    log "extracting into $LSP_ROOT_TOOLS"
    tar -xzf "$archive" -C "$LSP_ROOT_TOOLS" --strip-components=1
    if [ -d "$LSP_ROOT_TOOLS/wheels" ]; then
        log "cmake-language-server: building the venv from the archive's wheels"
        step cmake-language-server unpack_cmake
    fi
    command -v node >/dev/null ||
        printf 'warning: node is not on PATH: docker-langserver and bash-language-server need it\n' >&2
    INSTALLED=" $(cd "$BIN" && echo ./* | sed 's|\./||g')"
    summary
    [ -z "$FAILED" ]
}

# spack_prefix PACKAGE: install prefix of PACKAGE in the environment, if any.
spack_prefix() {
    "$SPACK" -e "$SPACK_ENV_DIR" find --format '{prefix}' "$1" 2>/dev/null | head -n 1 || true
}

# spack_link COMMAND PACKAGE: link COMMAND from PACKAGE's prefix into bin.
spack_link() {
    local prefix
    prefix="$(spack_prefix "$2")"
    if [ -n "$prefix" ] && [ -x "$prefix/bin/$1" ]; then
        ln -sf "$prefix/bin/$1" "$BIN/$1"
        log "$1: linked from Spack ($prefix)"
        SPACK_PROVIDED="$SPACK_PROVIDED $1"
        INSTALLED="$INSTALLED $1(spack)"
    fi
}

# Spack's own bin/plantuml only works in an activated environment (it needs
# java on PATH and PLANTUML_JAR_LOCATION), so write one with full paths to
# the environment's jar, Java and dot, and link the jar where init.el looks.
spack_plantuml() {
    local prefix java="" dot="" p
    prefix="$(spack_prefix plantuml)"
    [ -n "$prefix" ] && [ -f "$prefix/bin/plantuml.jar" ] || return 0
    for p in "$(spack_prefix openjdk)"/bin/java "$(spack_prefix openjdk)"/Contents/Home/bin/java; do
        if [ -x "$p" ]; then java="$p"; break; fi
    done
    if [ -z "$java" ]; then
        log "plantuml: no openjdk in the Spack environment, using java from PATH"
        java=java
    fi
    p="$(spack_prefix graphviz)"
    [ -n "$p" ] && [ -x "$p/bin/dot" ] && dot="$p/bin/dot"
    mkdir -p "$LSP_ROOT_TOOLS/plantuml"
    ln -sf "$prefix/bin/plantuml.jar" "$LSP_ROOT_TOOLS/plantuml/plantuml.jar"
    rm -f "$BIN/plantuml"
    {
        echo '#!/bin/sh'
        echo '# Written by lsp-servers.sh spack: PlantUML from the Spack environment.'
        [ -z "$dot" ] || printf 'GRAPHVIZ_DOT="%s"; export GRAPHVIZ_DOT\n' "$dot"
        printf 'exec "%s" -Djava.awt.headless=true -jar "%s" "$@"\n' "$java" "$prefix/bin/plantuml.jar"
    } >"$BIN/plantuml"
    chmod +x "$BIN/plantuml"
    log "plantuml: from Spack ($prefix)"
    SPACK_PROVIDED="$SPACK_PROVIDED plantuml"
    INSTALLED="$INSTALLED plantuml(spack)"
}

spack_install() {
    local node_prefix npm_prefix python_prefix p
    SPACK="${SPACK:-spack}"
    command -v "$SPACK" >/dev/null || die "spack not found: put it on PATH or set SPACK"
    SPACK_ENV_DIR="${LSP_SPACK_ENV:-$(cd "$(dirname "$0")" && pwd)/spack-emacs-env}"
    [ -f "$SPACK_ENV_DIR/spack.yaml" ] || die "no spack.yaml in $SPACK_ENV_DIR"
    BIN="$LSP_ROOT_TOOLS/bin"
    mkdir -p "$BIN"

    log "installing the Spack environment in $SPACK_ENV_DIR"
    "$SPACK" -e "$SPACK_ENV_DIR" install

    spack_link clangd llvm
    spack_link shellcheck shellcheck
    spack_link ruff py-ruff
    spack_link rg ripgrep
    spack_plantuml

    node_prefix="$(spack_prefix node-js)"
    npm_prefix="$(spack_prefix npm)"
    if [ -n "$node_prefix" ] && [ -x "$node_prefix/bin/node" ]; then
        SPACK_NODE="$node_prefix/bin/node"
        PATH="$node_prefix/bin:$PATH"
    fi
    if [ -n "$npm_prefix" ] && [ -x "$npm_prefix/bin/npm" ]; then
        PATH="$npm_prefix/bin:$PATH"
    fi
    python_prefix="$(spack_prefix python)"
    if [ -n "$python_prefix" ]; then
        # A Spack build has python3; an external may only have python3.X.
        for p in "$python_prefix"/bin/python3 "$python_prefix"/bin/python3.[0-9]*; do
            case "$p" in *-config) continue ;; esac
            if [ -x "$p" ]; then
                SPACK_PYTHON_BIN="$p"
                break
            fi
        done
    fi

    install_all
    summary
    [ -z "$FAILED" ]
}

case "${1:-}" in
    spack) spack_install ;;
    "") BIN="$LSP_ROOT_TOOLS/bin"; install_all; summary; [ -z "$FAILED" ] ;;
    pack) shift; pack "$@" ;;
    unpack) shift; unpack "$@" ;;
    -h | --help) usage ;;
    *) usage >&2; exit 2 ;;
esac
