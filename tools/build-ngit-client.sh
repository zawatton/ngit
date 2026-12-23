#!/bin/sh
# Build the optional static Linux x86-64 launcher.
set -eu
ulimit -v 8388608
case "$(uname -sm)" in 'Linux x86_64') ;; *) exit 0 ;; esac
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P)
compiler=${NGIT_NELISP_COMPILER_ROOT:-${NGIT_NELISP_ROOT:-$root/../nelisp}}
[ -r "$compiler/lisp/nelisp-aot-compiler.el" ] || exit 0
compiler=$(CDPATH= cd -- "$compiler" && pwd -P)
default=$root/bin/ngit-client
output=${1:-$default}
emacs=${EMACS:-emacs}
deps=$root/target/ngit-client.deps

fresh() {
    [ -x "$output" ] && [ -r "$deps" ] || return 1
    [ ! "$deps" -nt "$output" ] && [ ! "$output" -nt "$deps" ] || return 1
    for input in "$root/lisp/ngit-client-source.el" "$root/lisp/ngit-cli.el" \
                 "$root/tools/compile-ngit-client.el" "$root/tools/build-ngit-client.sh"; do
        [ -f "$input" ] && [ ! "$input" -nt "$output" ] || return 1
    done
    {
        IFS= read -r recorded_compiler && [ "$recorded_compiler" = "$compiler_id" ] || return 1
        while IFS= read -r input; do
            [ -f "$compiler/$input" ] || return 1
            case $input in
                *.el) source=$input ;;
                *.elc) source=${input%c} ;;
                *) return 1 ;;
            esac
            [ ! "$compiler/$source" -nt "$output" ] &&
                [ ! "$compiler/${source}c" -nt "$output" ] || return 1
        done
        return 0
    } <"$deps"
}

if [ "$output" = "$default" ]; then
    compiler_id=$(stat -Lc '%d:%i' "$compiler")
    fresh && exit 0
    mkdir -p -- "$root/target"
    exec 9>"$root/target/ngit-client.lock"
    flock 9
    fresh && exit 0
else
    mkdir -p -- "$(dirname -- "$output")"
fi

started=
cleanup() {
    status=$?
    if [ -n "$started" ]; then rm -f -- "$started"; fi
    if [ "$status" -ne 0 ] && [ "$output" = "$default" ]; then rm -f -- "$output" "$deps"; fi
}
trap cleanup EXIT
trap 'exit 1' HUP INT TERM
started=$(mktemp "$output.start.XXXXXX")
set -- "$root/lisp/ngit-client-source.el" "$output" "$started"
if [ "$output" = "$default" ]; then
    set -- "$@" "$deps" "$compiler" "$compiler_id"
fi
"$emacs" --batch -Q \
    --eval '(setq max-lisp-eval-depth 20000 load-prefer-newer t)' \
    -L "$compiler/lisp" -L "$compiler/src" \
    -l "$root/tools/compile-ngit-client.el" \
    "$@"
