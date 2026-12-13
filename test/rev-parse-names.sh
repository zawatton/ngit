#!/bin/sh
# Compare rev-parse name and output modes with Git 2.47.3.
# Usage: sh test/rev-parse-names.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
cd "$TMPDIR" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1; then
  echo "rev-parse-names: TMPDIR is inside a repository; set it elsewhere" >&2
  exit 1
fi
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d) || exit 1
trap 'rm -rf "$out"' EXIT HUP INT TERM
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$HOME" "$XDG_CONFIG_HOME" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit"

git init -q -b main "$out/r" && cd "$out/r" || exit 1
echo base > f && git add f && git commit -qm base || exit 1
base=$(git rev-parse HEAD) || exit 1
echo main >> f && git commit -qam main || exit 1
main=$(git rev-parse HEAD) || exit 1
git checkout -q -b side "$base" || exit 1
echo side > side && git add side && git commit -qm side || exit 1
side=$(git rev-parse HEAD) || exit 1
git checkout -q main && git merge -q --no-ff -m merge side || exit 1
git tag v1 HEAD~1 || exit 1
git tag -a -m annotated v2 HEAD || exit 1
git branch topic HEAD~1 || exit 1
git tag topic HEAD~1 || exit 1
git remote add origin "$out/r" && git fetch -q origin || exit 1
git branch --set-upstream-to=origin/main main >/dev/null 2>&1 || exit 1
git checkout -q side && git checkout -q main || exit 1

fail=0 pass=0
check() {
  git "$@" >"$out/go" 2>"$out/ge"; gr=$?
  "$ngit" "$@" >"$out/no" 2>"$out/ne"; nr=$?
  if [ "$gr" = "$nr" ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL $* (rc $gr/$nr)"
    diff -u "$out/go" "$out/no" | head -8 || :
    diff -u "$out/ge" "$out/ne" | head -8 || :
  fi
}
ulimit -v 8388608 || exit 1

# Basic symbolic forms, dwim-ref ambiguity and full reference names.
for r in HEAD main side v1 v2 refs/heads/main refs/remotes/origin/main \
         refs/tags/v1 refs/tags/v2 refs/heads/topic refs/tags/topic \
         main^{commit} main^{tree} main^1 main~1 "$base"; do
  check rev-parse --symbolic "$r"
  check rev-parse --symbolic-full-name "$r"
done
for r in topic refs/heads/topic refs/tags/topic HEAD main side v1 \
         refs/remotes/origin/main no-such-ref; do
  check rev-parse --symbolic-full-name "$r"
done

# Upstream, push and prior-checkout shorthands, including full-name output.
for r in '@{u}' 'main@{u}' '@{upstream}' '@{push}' 'main@{push}' \
         '@{-1}' '@{-1}~1' 'side@{u}' 'no-such@{u}'; do
  check rev-parse "$r"
  check rev-parse --symbolic "$r"
  check rev-parse --symbolic-full-name "$r"
done

# Detached HEAD and the available ref namespaces, plus revision sets.
for r in main..side side..main main...side side...main ..main main.. \
         '^main' --all --branches --tags --remotes; do
  check rev-parse "$r"
done
check rev-parse --not main
check rev-parse --not main --not side
check rev-parse --not main side
check rev-parse --symbolic --all
check rev-parse --symbolic-full-name --all
check rev-parse --symbolic --branches
check rev-parse --symbolic --tags
check rev-parse --symbolic --remotes
check rev-parse --symbolic main...side
check rev-parse --symbolic-full-name main...side
check rev-parse --symbolic-full-name side...main
git checkout -q --detach HEAD || exit 1
check rev-parse --symbolic HEAD
check rev-parse --symbolic-full-name HEAD
check rev-parse --abbrev-ref HEAD
git checkout -q main || exit 1

# Strict and loose abbreviation, shell quoting, and local environment vars.
for r in HEAD main side v1 topic refs/remotes/origin/main; do
  check rev-parse --abbrev-ref "$r"
  check rev-parse --abbrev-ref=strict "$r"
  check rev-parse --abbrev-ref=loose "$r"
done
check rev-parse --abbrev-ref=loose refs/heads/topic
check rev-parse --abbrev-ref=loose refs/tags/topic
check rev-parse --abbrev-ref --symbolic-full-name main
check rev-parse --sq -- main 'two words' "a'b" '--leading-dash'
check rev-parse --sq HEAD -- main '^main' 'two words'
nl='
'
check rev-parse --sq-quote '' main 'two words' "a'b" 'x!y' "line${nl}break"
check rev-parse --sq-quote
check rev-parse HEAD --sq-quote main
check rev-parse --local-env-vars

# These modes are also useful outside a work tree.
cd "$out" || exit 1
check rev-parse --local-env-vars
check rev-parse --local-env-vars --sq
check rev-parse --sq-quote '' main 'two words' "a'b" 'x!y' "line${nl}break"

echo "rev-parse-names: $pass passed, $fail failed"
[ "$fail" = 0 ] && [ "$pass" -ge 50 ]
