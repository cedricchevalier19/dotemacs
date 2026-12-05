#!/usr/bin/env bash
# Check that spack.yaml concretizes on Linux, in a container (Docker or
# Podman). It only solves the environment: nothing is built.
#
# Usage: spack-emacs-env/check-linux.sh [--arch amd64|arm64]
#   --arch   CPU of the Linux machine to check for (default amd64, i.e.
#            x86_64; on a Mac with Apple silicon it runs under emulation)
#
# Environment: CONTAINER_ENGINE  docker or podman (default: whichever is found)
set -euo pipefail

here="$(cd "$(dirname "$0")" && pwd)"
arch=amd64
while [ $# -gt 0 ]; do
    case "$1" in
        --arch) [ $# -ge 2 ] || { echo "--arch needs a value" >&2; exit 2; }; arch="$2"; shift ;;
        -h | --help) sed -n '2,9p' "$0" | sed 's/^# \{0,1\}//'; exit 0 ;;
        *) echo "unknown option: $1" >&2; exit 2 ;;
    esac
    shift
done

engine="${CONTAINER_ENGINE:-}"
if [ -z "$engine" ]; then
    engine="$(command -v docker || command -v podman || true)"
fi
[ -n "$engine" ] || { echo "error: neither docker nor podman found" >&2; exit 1; }

image="spack-emacs-env-check:$arch"
echo "==> building $image (only slow the first time)"
# No build context: the image needs nothing from this folder.
"$engine" build --quiet --platform "linux/$arch" -t "$image" - <"$here/Containerfile" >/dev/null

echo "==> concretizing spack.yaml for linux/$arch"
# spack.yaml is mounted read-only and copied, so the check writes no
# spack.lock or .spack-env/ here.
# The image's entrypoint would read the command as a spack subcommand.
# shellcheck disable=SC2016 # the script expands inside the container
"$engine" run --rm --platform "linux/$arch" --entrypoint /bin/bash \
    -v "$here/spack.yaml:/src/spack.yaml:ro" "$image" \
    -c '
        set -euo pipefail
        PATH="$SPACK_ROOT/bin:$PATH"
        mkdir -p /tmp/env && cp /src/spack.yaml /tmp/env/
        spack -e /tmp/env concretize >/tmp/concretize.log 2>&1 || {
            cat /tmp/concretize.log; exit 1; }
        echo "Root specs:"
        spack -e /tmp/env find -c --no-groups 2>/dev/null | sed -n "/root specs/,/^$/p" | sed 1d
        echo "Packages to build: $(spack -e /tmp/env spec -I 2>/dev/null | grep -c "^ - ")"
    '
