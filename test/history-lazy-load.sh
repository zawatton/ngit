#!/bin/sh
# Guard the history command fast paths against loading optional output code.
# Usage: TMPDIR=/outside/repository sh test/history-lazy-load.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
: "${NGIT_NELISP:?set NGIT_NELISP to the NeLisp executable}"
: "${NGIT_NELISP_ROOT:?set NGIT_NELISP_ROOT to the NeLisp source tree}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
out=$(mktemp -d "${TMPDIR%/}/ngit-history-lazy.XXXXXX") || exit 1
trap 'rm -rf "$out"' EXIT HUP INT TERM
case "$out/" in "$root/"*) echo 'history-lazy-load: TMPDIR must be outside repository'; exit 1;; esac
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$XDG_CONFIG_HOME" "$out/repo" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE='1700000000 +0000' GIT_COMMITTER_DATE='1700000000 +0000'
git init -q -b main "$out/repo" || exit 1
cd "$out/repo" || exit 1
printf 'old\n' >file && git add file && git commit -qm base || exit 1
printf 'new\n' >file && git commit -qam change || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1

# Record actual files added to load-history, including the resolved .el/.elc
# filename. This avoids ptrace requirements and ignores failed file probes.
cat >"$out/trace-load.el" <<'ELISP' || exit 1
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
  label=$1; shift
  trace="$out/$label.trace"
  git "$@" >"$out/$label.git.out" 2>"$out/$label.git.err"
  git_rc=$?
  : >"$trace"
  run_ngit "$trace" "$@" >"$out/$label.out" 2>"$out/$label.err"
  rc=$?
  if [ "$rc" -ne 0 ] || [ "$git_rc" -ne "$rc" ] || ! cmp -s "$out/$label.git.out" "$out/$label.out" || ! cmp -s "$out/$label.git.err" "$out/$label.err"; then
    echo "FAIL $label: launch/output/exit differs (git/ngit $git_rc/$rc)"
    sed -n '1,8p' "$out/$label.err"
    fail=$((fail + 1)); return
  fi
  for module in ngit-diff-format ngit-diff-stat ngit-display-width ngit-history-output ngit-log-diff-options ngit-patch-diff-options ngit-show-options; do
    if grep -E "(^|/)${module}\.elc?$" "$trace" >/dev/null; then
      echo "FAIL $label: loaded $module ($(grep -E "(^|/)${module}\.elc?$" "$trace" | head -1))"; fail=$((fail + 1))
    else
      pass=$((pass + 1))
    fi
  done
  if [ "$label" = format-patch ]; then
    if grep -E '(^|/)ngit-format-patch\.elc$' "$trace" >/dev/null; then
      pass=$((pass + 1))
    else
      echo 'FAIL format-patch: did not load compiled ngit-format-patch.elc'; fail=$((fail + 1))
    fi
  fi
}
check_positive() {
  trace="$out/positive.trace"
  : >"$trace"
  run_ngit "$trace" show --src-prefix=x --format= >"$out/positive.out" 2>"$out/positive.err"
  rc=$?
  if [ "$rc" -eq 0 ] && grep -E '(^|/)ngit-diff-format\.elc?$' "$trace" >/dev/null; then
    pass=$((pass + 1))
  else
    echo "FAIL positive control: diff-format was not loaded (exit $rc)"
    sed -n '1,8p' "$out/positive.err"
    fail=$((fail + 1))
  fi
}
check show-stat show --stat
check log-stat log -3 --stat
check format-patch format-patch --stdout -1
check_positive
echo "history-lazy-load: $pass passed, $fail failed"
[ "$fail" -eq 0 ]
