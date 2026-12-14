#!/bin/sh
# Ensure approxidate support loads only for date limits and reflog selectors.
# Usage: TMPDIR=/outside/repository sh test/log-date-lazy-load.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
: "${NGIT_NELISP:?set NGIT_NELISP to the NeLisp executable}"
: "${NGIT_NELISP_ROOT:?set NGIT_NELISP_ROOT to the NeLisp source tree}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
out=$(mktemp -d "${TMPDIR%/}/ngit-date-lazy.XXXXXX") || exit 1
trap 'rm -rf "$out"' EXIT HUP INT TERM
case "$out/" in "$root/"*) echo 'log-date-lazy-load: TMPDIR must be outside repository'; exit 1;; esac
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$XDG_CONFIG_HOME" "$out/repo" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE='1700000000 +0000' GIT_COMMITTER_DATE='1700000000 +0000'
git init -q -b main "$out/repo" || exit 1
cd "$out/repo" || exit 1
printf 'base\n' >file && git add file && git commit -qm base || exit 1
printf 'change\n' >file && git commit -qam change || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1

cat >"$out/trace-load.el" <<'ELISP'
;;; -*- lexical-binding: t; -*-
(let ((original-load (symbol-function 'load)))
  (fset 'load
        (lambda (&rest args)
          (let ((before load-history)
                (result (apply original-load args)))
            (dolist (entry load-history)
              (unless (memq entry before)
                (with-temp-buffer
                  (insert (format "%s\n" (car entry)))
                  (write-region (point-min) (point-max)
                                (getenv "NGIT_LOAD_TRACE") t 'silent))))
            result))))
ELISP
run_ngit() {
  trace=$1; shift
  n=$#
  while [ "$n" -gt 0 ]; do
    arg=$1; shift; set -- "$@" "@$arg"; n=$((n - 1))
  done
  NGIT_LOAD_TRACE="$trace" "$NGIT_NELISP" --load "$out/trace-load.el" \
    --load "$root/lisp/ngit-main.el" -- --@ "$@"
}
pass=0 fail=0
check() {
  label=$1 expect_date=$2; shift 2
  trace="$out/$label.trace"
  git "$@" >"$out/$label.git.out" 2>"$out/$label.git.err"
  git_rc=$?
  : >"$trace"
  run_ngit "$trace" "$@" >"$out/$label.out" 2>"$out/$label.err"
  rc=$?
  if [ "$rc" -ne "$git_rc" ] || ! cmp -s "$out/$label.git.out" "$out/$label.out" || ! cmp -s "$out/$label.git.err" "$out/$label.err"; then
    echo "FAIL $label: output or exit differs (git/ngit $git_rc/$rc)"
    sed -n '1,8p' "$out/$label.err"
    fail=$((fail + 1)); return
  fi
  if grep -E '(^|/)ngit-date\.elc?$' "$trace" >/dev/null; then loaded=yes; else loaded=no; fi
  if [ "$loaded" = "$expect_date" ]; then pass=$((pass + 1));
  else echo "FAIL $label: ngit-date loaded=$loaded expected=$expect_date"; fail=$((fail + 1)); fi
}
check plain-log no log -1
check date-limit yes log -3 --since=2026-01-01
check reflog-date yes rev-parse 'HEAD@{2023-11-14}'
echo "log-date-lazy-load: $pass passed, $fail failed"
[ "$fail" -eq 0 ]
