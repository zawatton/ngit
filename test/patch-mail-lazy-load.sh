#!/bin/sh
# Ensure apply does not load format-patch email header formatting helpers.
# Usage: TMPDIR=/outside/repository NGIT_NELISP=... NGIT_NELISP_ROOT=... sh test/patch-mail-lazy-load.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
: "${NGIT_NELISP:?set NGIT_NELISP to the NeLisp executable}"
: "${NGIT_NELISP_ROOT:?set NGIT_NELISP_ROOT to the NeLisp source tree}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
out=$(mktemp -d "${TMPDIR%/}/ngit-patch-mail-lazy.XXXXXX") || exit 1
trap 'rm -rf "$out"' EXIT HUP INT TERM
case "$out/" in "$root/"*) echo 'patch-mail-lazy-load: TMPDIR must be outside repository'; exit 1;; esac
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE='1700000000 +0000' GIT_COMMITTER_DATE='1700000000 +0000'
git init -q -b main "$out/repo" || exit 1
cd "$out/repo" || exit 1
printf 'before\n' >file && git add file && git commit -qm base || exit 1
printf 'after\n' >file && git commit -qam change || exit 1
git diff HEAD^ HEAD >"$out/change.patch" || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1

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
            (when (fboundp 'ngit-patch--from)
              (with-temp-buffer
                (insert "mail-helper-defined\n")
                (write-region (point-min) (point-max)
                              (getenv "NGIT_LOAD_TRACE") t 'silent)))
            result))))
ELISP
run_ngit() {
  trace=$1; shift
  n=$#
  while [ "$n" -gt 0 ]; do arg=$1; shift; set -- "$@" "@$arg"; n=$((n - 1)); done
  NGIT_LOAD_TRACE="$trace" "$NGIT_NELISP" --load "$out/trace-load.el" \
    --load "$root/lisp/ngit-main.el" -- --@ "$@"
}

pass=0 fail=0
trace="$out/apply.trace"
: >"$trace"
git apply --stat "$out/change.patch" >"$out/apply.git.out" 2>"$out/apply.git.err"
git_rc=$?
run_ngit "$trace" apply --stat "$out/change.patch" >"$out/apply.out" 2>"$out/apply.err"
rc=$?
if [ "$git_rc" -eq "$rc" ] && cmp -s "$out/apply.git.out" "$out/apply.out" && cmp -s "$out/apply.git.err" "$out/apply.err"; then
  pass=$((pass + 1))
else
  echo "FAIL apply --stat: output/exit differs (git/ngit $git_rc/$rc)"
  fail=$((fail + 1))
fi
if grep -E '(^|/)ngit-format-patch\.elc?$' "$trace" >/dev/null; then
  echo 'FAIL apply --stat: loaded ngit-format-patch'
  fail=$((fail + 1))
else
  pass=$((pass + 1))
fi
if grep -x 'mail-helper-defined' "$trace" >/dev/null; then
  echo 'FAIL apply --stat: ngit-patch--from was defined'
  fail=$((fail + 1))
else
  pass=$((pass + 1))
fi

trace="$out/format-patch.trace"
: >"$trace"
git format-patch --stdout -1 HEAD >"$out/format-patch.git.out" 2>"$out/format-patch.git.err"
git_rc=$?
run_ngit "$trace" format-patch --stdout -1 HEAD >"$out/format-patch.out" 2>"$out/format-patch.err"
rc=$?
if [ "$git_rc" -eq "$rc" ] && cmp -s "$out/format-patch.git.out" "$out/format-patch.out" && cmp -s "$out/format-patch.git.err" "$out/format-patch.err"; then
  pass=$((pass + 1))
else
  echo "FAIL format-patch: output/exit differs (git/ngit $git_rc/$rc)"
  fail=$((fail + 1))
fi
if grep -E '(^|/)ngit-format-patch\.elc$' "$trace" >/dev/null; then
  pass=$((pass + 1))
else
  echo 'FAIL format-patch: did not load compiled ngit-format-patch.elc'
  fail=$((fail + 1))
fi
if grep -x 'mail-helper-defined' "$trace" >/dev/null; then
  pass=$((pass + 1))
else
  echo 'FAIL format-patch: ngit-patch--from was not defined after loading format-patch'
  fail=$((fail + 1))
fi

trace="$out/log-email.trace"
: >"$trace"
git log --format=email -1 HEAD >"$out/log-email.git.out" 2>"$out/log-email.git.err"
git_rc=$?
run_ngit "$trace" log --format=email -1 HEAD >"$out/log-email.out" 2>"$out/log-email.err"
rc=$?
if [ "$git_rc" -eq "$rc" ] && cmp -s "$out/log-email.git.out" "$out/log-email.out" && cmp -s "$out/log-email.git.err" "$out/log-email.err"; then
  pass=$((pass + 1))
else
  echo "FAIL log email: output/exit differs (git/ngit $git_rc/$rc)"
  fail=$((fail + 1))
fi
if grep -E '(^|/)ngit-format-patch\.elc$' "$trace" >/dev/null; then
  pass=$((pass + 1))
else
  echo 'FAIL log email: did not load compiled ngit-format-patch.elc'
  fail=$((fail + 1))
fi
if grep -x 'mail-helper-defined' "$trace" >/dev/null; then
  pass=$((pass + 1))
else
  echo 'FAIL log email: ngit-patch--from was not defined after loading format-patch'
  fail=$((fail + 1))
fi
echo "patch-mail-lazy-load: $pass passed, $fail failed"
[ "$fail" -eq 0 ]
