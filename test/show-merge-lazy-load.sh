#!/bin/sh
# Ensure ordinary show output skips the cold combined-diff renderer.
# Usage: TMPDIR=/outside/repository NGIT_NELISP=... NGIT_NELISP_ROOT=... sh test/show-merge-lazy-load.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
: "${NGIT_NELISP:?set NGIT_NELISP to the NeLisp executable}"
: "${NGIT_NELISP_ROOT:?set NGIT_NELISP_ROOT to the NeLisp source tree}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
out=$(mktemp -d "${TMPDIR%/}/ngit-show-merge-lazy.XXXXXX") || exit 1
trap 'rm -rf "$out"' EXIT HUP INT TERM
case "$out/" in "$root/"*) echo 'show-merge-lazy-load: TMPDIR must be outside repository'; exit 1;; esac
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE='1700000000 +0000' GIT_COMMITTER_DATE='1700000000 +0000'
git init -q -b main "$out/repo" || exit 1
cd "$out/repo" || exit 1
printf 'one\ntwo\nthree\nfour\nfive\nsix\nseven\neight\nnine\n' >file && git add file && git commit -qm base || exit 1
git checkout -qb topic || exit 1
printf 'topic\ntwo\nthree\nfour\nfive\nsix\nseven\neight\nnine\n' >file && git commit -qam topic || exit 1
git checkout -q main || exit 1
printf 'one\ntwo\nthree\nfour\nfive\nsix\nseven\neight\nmain\n' >file && git commit -qam main || exit 1
git merge -q --no-ff topic -m merge || exit 1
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
trace="$out/ordinary.trace"
: >"$trace"
git show --stat HEAD^2 >"$out/ordinary.git.out" 2>"$out/ordinary.git.err"
git_rc=$?
run_ngit "$trace" show --stat HEAD^2 >"$out/ordinary.out" 2>"$out/ordinary.err"
rc=$?
if [ "$git_rc" -eq "$rc" ] && cmp -s "$out/ordinary.git.out" "$out/ordinary.out" && cmp -s "$out/ordinary.git.err" "$out/ordinary.err"; then
  pass=$((pass + 1))
else
  echo "FAIL ordinary show --stat: output/exit differs (git/ngit $git_rc/$rc)"
  fail=$((fail + 1))
fi
if grep -E '(^|/)ngit-show-merge\.elc$' "$trace" >/dev/null; then
  echo 'FAIL ordinary show --stat: loaded ngit-show-merge'
  fail=$((fail + 1))
else
  pass=$((pass + 1))
fi

trace="$out/combined.trace"
: >"$trace"
git show -c --format= HEAD >"$out/combined.git.out" 2>"$out/combined.git.err"
git_rc=$?
run_ngit "$trace" show -c --format= HEAD >"$out/combined.out" 2>"$out/combined.err"
rc=$?
if [ "$git_rc" -eq "$rc" ] && cmp -s "$out/combined.git.out" "$out/combined.out" && cmp -s "$out/combined.git.err" "$out/combined.err"; then
  pass=$((pass + 1))
else
  echo "FAIL combined show: output/exit differs (git/ngit $git_rc/$rc)"
  fail=$((fail + 1))
fi
if grep -E '(^|/)ngit-show-merge\.elc$' "$trace" >/dev/null; then
  pass=$((pass + 1))
else
  echo 'FAIL combined show: did not load compiled ngit-show-merge.elc'
  fail=$((fail + 1))
fi

trace="$out/combined-log.trace"
: >"$trace"
git log -c --format= HEAD >"$out/combined-log.git.out" 2>"$out/combined-log.git.err"
git_rc=$?
run_ngit "$trace" log -c --format= HEAD >"$out/combined-log.out" 2>"$out/combined-log.err"
rc=$?
if [ "$git_rc" -eq "$rc" ] && cmp -s "$out/combined-log.git.out" "$out/combined-log.out" && cmp -s "$out/combined-log.git.err" "$out/combined-log.err"; then
  pass=$((pass + 1))
else
  echo "FAIL combined log: output/exit differs (git/ngit $git_rc/$rc)"
  fail=$((fail + 1))
fi
if grep -E '(^|/)ngit-show-merge\.elc$' "$trace" >/dev/null; then
  pass=$((pass + 1))
else
  echo 'FAIL combined log: did not load compiled ngit-show-merge.elc'
  fail=$((fail + 1))
fi
echo "show-merge-lazy-load: $pass passed, $fail failed"
[ "$fail" -eq 0 ]
