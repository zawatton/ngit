#!/bin/sh
# Build the process-independent machine code for one NeLisp executable.
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
fail() {
    echo "build-native-codecs: $1" >&2
    exit "${2:-1}"
}

case ${1:-} in
    --missing)
        [ "$#" -eq 4 ] || fail 'expected binary, cache path and codec feature'
        binary=$2
        expected=$3
        NGIT_NATIVE_CODEC_CACHE_DIR=$(dirname "$expected")
        export NGIT_NATIVE_CODEC_CACHE_DIR
        case $4 in
            ngit-codec-checksum-source) set -- checksum ;;
            ngit-codec-inflate-source) set -- inflate ;;
            ngit-codec-deflate-source) set -- deflate ;;
            ngit-codec-xdiff-source) set -- xdiff ;;
            *) fail "unknown codec feature: $4" ;;
        esac
        ;;
    *)
        : "${NGIT_NELISP:=nelisp}"
        binary=$("$NGIT_NELISP" --eval \
            '(progn (princ (file-symlink-p "/proc/self/exe")) (terpri) (kill-emacs 0))')
        expected=
        ;;
esac

[ -x "$binary" ] || fail "cannot locate the NeLisp executable: $binary"
: "${NGIT_NATIVE_CODEC_CACHE_DIR:=target/native-codecs}"
case $NGIT_NATIVE_CODEC_CACHE_DIR in
    /*) ;;
    *) NGIT_NATIVE_CODEC_CACHE_DIR=$root/$NGIT_NATIVE_CODEC_CACHE_DIR ;;
esac
export NGIT_NATIVE_CODEC_CACHE_DIR
mkdir -p "$NGIT_NATIVE_CODEC_CACHE_DIR" || fail 'cannot create cache directory' 12
command -v flock >/dev/null 2>&1 || fail 'flock is required' 13
exec 9>>"$NGIT_NATIVE_CODEC_CACHE_DIR/.build.lock"
flock -x 9 || fail 'cannot lock cache directory' 12
if [ -n "$expected" ] && [ -e "$expected" ]; then
    exit 0
fi

if [ -z "${NGIT_NELISP_COMPILER_ROOT:-}" ]; then
    if [ -n "${NGIT_NELISP_ROOT:-}" ] && [ -r "$NGIT_NELISP_ROOT/lisp/nelisp-aot-compiler.el" ]; then
        NGIT_NELISP_COMPILER_ROOT=$NGIT_NELISP_ROOT
    else
        NGIT_NELISP_COMPILER_ROOT=$root/../nelisp
    fi
fi
[ -r "$NGIT_NELISP_COMPILER_ROOT/lisp/nelisp-aot-compiler.el" ] ||
    fail "set NGIT_NELISP_COMPILER_ROOT to the NeLisp compiler source (checked $NGIT_NELISP_COMPILER_ROOT)" 10
command -v "${EMACS:-emacs}" >/dev/null 2>&1 || fail "GNU Emacs is required (checked ${EMACS:-emacs})" 11
exec "${EMACS:-emacs}" --batch -Q \
    --eval '(setq max-lisp-eval-depth 20000 load-prefer-newer t)' -L "$root/lisp" \
    -L "$NGIT_NELISP_COMPILER_ROOT/lisp" -L "$NGIT_NELISP_COMPILER_ROOT/src" \
    -l "$root/tools/compile-native-codecs.el" \
    "$binary" "$@"
