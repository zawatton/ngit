#!/bin/sh
# Compare Git and ngit copy detection across diff, log, show and no-index.
# Usage: TMPDIR=/outside/repository sh test/diff-copies.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d) || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$HOME" "$XDG_CONFIG_HOME" "$out/repo" "$out/left" "$out/right" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit" repo="$out/repo"
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "diff-copies: $out is inside a repository; set TMPDIR elsewhere"
  exit 1
fi
pass=0 fail=0
check() {
  label=$1; shift
  git "$@" >"$out/go" 2>"$out/ge"; gr=$?
  "$ngit" "$@" >"$out/no" 2>"$out/ne"; nr=$?
  if [ "$gr" = "$nr" ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1))
    printf 'FAIL %s (exit %s/%s)\n' "$label" "$gr" "$nr"
    cmp "$out/go" "$out/no" || :
    cmp "$out/ge" "$out/ne" || :
  fi
}

# Distinctive 20-line bodies make similarity decisions deterministic.
# `changed` is edited as exact and modified copies are introduced; `stable`
# supplies a distinct unchanged source detectable only with
# --find-copies-harder. Tie candidates share their own distinct payload.
# Rewrite candidates exercise -B/-M and equal-score ordering.
git init -q -b main "$repo" && cd "$repo" || exit 1
mkdir -p payload || exit 1
i=1
while [ "$i" -le 20 ]; do
  printf 'shared payload line %02d: the quick brown fox jumps over the lazy dog\n' "$i"
  i=$((i + 1))
done > payload/changed
cp payload/changed payload/stable || exit 1
cp payload/changed payload/rewrite-me || exit 1
cp payload/changed payload/tie-a || exit 1
cp payload/changed payload/tie-b || exit 1
sed 's/shared payload/stable payload/' payload/stable > "$out/stable" && mv "$out/stable" payload/stable || exit 1
sed 's/shared payload/tie payload/' payload/tie-a > "$out/tie" && mv "$out/tie" payload/tie-a || exit 1
cp payload/tie-a payload/tie-b || exit 1
sed 's/shared payload/rewrite payload/' payload/rewrite-me > "$out/rewrite" && mv "$out/rewrite" payload/rewrite-me || exit 1
i=1
while [ "$i" -le 20 ]; do printf 'rewrite target original line %02d\n' "$i"; i=$((i + 1)); done > payload/rewrite-target
i=1
while [ "$i" -le 20 ]; do printf 'rename donor distinct payload line %02d\n' "$i"; i=$((i + 1)); done > payload/rename-donor
i=1
while [ "$i" -le 20 ]; do printf 'rename target unrelated payload line %02d\n' "$i"; i=$((i + 1)); done > payload/rename-target
printf 'partial rewrite original line %02d\n' 1 > payload/partial-rewrite
i=2
while [ "$i" -le 20 ]; do printf 'partial rewrite original line %02d\n' "$i" >> payload/partial-rewrite; i=$((i + 1)); done
printf 'binary\000payload\377old\n' > payload/binary-source
git add -A && git commit -qm base || exit 1
base=$(git rev-parse HEAD) || exit 1

cp payload/changed payload/copy-exact || exit 1
sed 's/line 10:/edited 10:/' payload/changed > payload/copy-edited || exit 1
cp payload/stable payload/stable-copy || exit 1
cp payload/binary-source "$out/binary-old" || exit 1
printf 'replacement binary\000payload\376new\n' > payload/binary-source
cp "$out/binary-old" payload/binary-copy || exit 1
cp payload/rewrite-me "$out/rewrite-old" || exit 1
printf 'replacement contents with no common lines\n' > payload/rewrite-me
cp "$out/rewrite-old" payload/rewrite-target || exit 1
git mv -f payload/rename-donor payload/rename-target || exit 1
{ i=1; while [ "$i" -le 7 ]; do printf 'partial rewrite original line %02d\n' "$i"; i=$((i + 1)); done; i=1; while [ "$i" -le 13 ]; do printf 'partial rewrite new line %02d\n' "$i"; i=$((i + 1)); done; } > payload/partial-rewrite
cp payload/tie-a payload/tie-copy || exit 1
printf 'changed source line\n' >> payload/changed
git add -A && GIT_AUTHOR_DATE="1700000010 +0000" GIT_COMMITTER_DATE="1700000010 +0000" \
  git commit -qm copies || exit 1
copies=$(git rev-parse HEAD) || exit 1

# Pin that Git 2.47.3 sees both changed-source and unchanged-source copies,
# and that break-rewrites exposes the intended rewrite pair.
git diff -C --summary "$base" "$copies" > "$out/git-default-summary" || exit 1
git diff -C --find-copies-harder --summary "$base" "$copies" > "$out/git-harder-summary" || exit 1
git diff -C -B -M --summary "$base" "$copies" > "$out/git-rewrite-summary" || exit 1
grep -q 'copy ' "$out/git-default-summary" || { echo 'diff-copies: Git default -C found no changed-source copy'; exit 1; }
grep -q 'copy ' "$out/git-harder-summary" || { echo 'diff-copies: Git -C --find-copies-harder found no copy'; exit 1; }
grep -q 'stable => stable-copy' "$out/git-harder-summary" || { echo 'diff-copies: Git harder mode missed unchanged source'; exit 1; }
if grep -q 'stable => stable-copy' "$out/git-default-summary"; then echo 'diff-copies: Git default -C unexpectedly used unchanged source'; exit 1; fi
grep -q 'rewrite' "$out/git-rewrite-summary" || { echo 'diff-copies: Git -B/-M fixture did not classify the rewrite'; exit 1; }
grep -q 'rewrite-me => rewrite-target' "$out/git-rewrite-summary" || { echo 'diff-copies: Git -B/-M did not pair rewritten source with tracked rename destination'; exit 1; }
grep -q '^ rename payload/{rename-donor => rename-target} (100%)$' "$out/git-rewrite-summary" || { echo 'diff-copies: Git -B/-M missed the deleted donor rename'; exit 1; }
grep -q 'rewrite payload/partial-rewrite' "$out/git-rewrite-summary" || { echo 'diff-copies: Git did not classify partial rewrite'; exit 1; }
grep -q 'tie-a => tie-copy' "$out/git-harder-summary" || { echo 'diff-copies: Git tie candidate order changed'; exit 1; }

for args in '-C' '-C.' '-C%' '-C101%' '-C --find-copies-harder' '-C --find-copies=90%' \
  '-C --find-copies=50%' '-C -M' '-C -B -M' '-C -B/70% -M' '-C -B%/% -M' \
  '-C --find-copies-harder -B -M' '-C --find-copies-harder --summary' \
  '-C -B30%/70% -M' '-C --find-copies-harder -B30%/70% -M' \
  '-C --break-rewrites=30%/70% -M' '-C --find-copies-harder --break-rewrites=30%/70% -M' \
  '-C -C' '--find-copies --find-copies' \
  '-C --find-copies-harder --stat' '-C --find-copies-harder --name-status' \
  '-C --find-copies-harder --raw' '-C --find-copies-harder --patch' \
  '-C --find-copies-harder --patch --raw' '-C --find-copies-harder --no-renames'; do
  # Intentional splitting passes one option string as separate arguments.
  # shellcheck disable=SC2086
  check "diff commit range $args" diff $args "$base" "$copies"
done
check 'diff default short cluster -C' diff -C "$base" "$copies"
check 'diff copy detection short cluster -C -M' diff -CM "$base" "$copies"
check 'diff copy and rewrite short cluster -C -B -M' diff -CBM "$base" "$copies"
check 'diff invalid copy short cluster -CC' diff -CC "$base" "$copies"
check 'diff invalid copy and rename short cluster -MC' diff -MC "$base" "$copies"
check 'diff rewrite line counts' diff -B30%/70% -M --stat "$base" "$copies"
check 'diff rewrite patch and summary' diff -B30%/70% -M --patch --summary "$base" "$copies"
check 'diff cached copy detection' diff --cached -C --find-copies-harder "$base"

# Work-tree and index cases include separate source/destination changes.
printf 'worktree edit\n' >> payload/changed
cp payload/stable payload/worktree-copy || exit 1
git add payload/worktree-copy || exit 1
for args in '-C' '-C --find-copies-harder' '-C --find-copies-harder --summary' \
  '-C --find-copies-harder --stat' '-C --find-copies-harder --name-status' \
  '-C --find-copies-harder --raw' '-C --find-copies-harder --patch'; do
  # Intentional option splitting.
  # shellcheck disable=SC2086
  check "diff worktree/index $args" diff $args
done
check 'diff staged copies with cached' diff --cached -C --find-copies-harder
check 'diff unstaged copies with worktree' diff -C --find-copies-harder
check 'diff unstaged plus cached copies' diff -C --find-copies-harder HEAD
cp payload/tie-a payload/intent-copy || exit 1
git add -N payload/intent-copy || exit 1
check 'diff intent-to-add copy' diff -C --find-copies-harder

check 'config diff.renames=copies on' -c diff.renames=copies diff --summary "$base" "$copies"
check 'config diff.renames=copies with harder' -c diff.renames=copies diff --find-copies-harder --name-status "$base" "$copies"
check 'explicit -C overrides diff.renames=false' -c diff.renames=false diff -C --summary "$base" "$copies"

# Commit presentation uses the copy engine and format-specific serializers.
for args in '-C' '-C --find-copies-harder' '-C --find-copies-harder --stat' \
  '-C --find-copies-harder --name-status' '-C --find-copies-harder --raw' \
  '-C --find-copies-harder --summary' '-C --find-copies-harder -p' \
  '-C --find-copies-harder -p --stat' '-C --find-copies-harder -p --raw'; do
  # Intentional option splitting.
  # shellcheck disable=SC2086
  check "log copy formats $args" log $args -1 "$copies"
  # shellcheck disable=SC2086
  check "show copy formats $args" show $args "$copies"
done
for args in '-B -M -C' '-B30%/70% -M -C' '--break-rewrites=30%/70% -M -C'; do
  # Intentional option splitting.
  # shellcheck disable=SC2086
  check "log rewrite formats $args" log $args --name-status --summary --raw -p --stat -1 "$copies"
  # shellcheck disable=SC2086
  check "show rewrite formats $args" show $args --name-status --summary --raw -p --stat "$copies"
done
check 'log copy commit range' log -C --find-copies-harder --name-status "$base..$copies"
check 'log follow rewritten rename destination' log --follow -B -M --name-status "$copies" -- payload/rewrite-target
check 'show copy source file path' show -C --find-copies-harder --name-status "$copies" -- payload/copy-exact
check 'log follow copies on unsupported path' log --follow --find-copies-harder -C --name-status "$copies" -- payload/copy-exact
check 'log double -C finds unchanged sources' log -C -C --name-status -1 "$copies"
check 'show double -C finds unchanged sources' show -C -C --stat --summary "$copies"
check 'log -C with diff.renames=copies finds unchanged sources' -c diff.renames=copies log -C --name-status -1 "$copies"
check 'log -C -C then --no-find-copies-harder' log -C -C --no-find-copies-harder --name-status -1 "$copies"
check 'show -C -C then -M keeps harder copies' show -C -C -M --name-status "$copies"
check 'log -M then -C -C' log -M -C -C --name-status -1 "$copies"
check 'diff.renames=copies with -C then --no-find-copies-harder' -c diff.renames=copies log -C --no-find-copies-harder --name-status -1 "$copies"
check 'diff no-renames then -C -C' show --no-renames -C -C --name-status "$copies"

# No-index directory diffs exercise copy detection on Git's two filesystem
# trees; the file-pair controls also pin the conventional difference exit.
printf 'same source\nsecond line\n' > "$out/left/source"
cp "$out/left/source" "$out/right/copy"
printf 'same source\nchanged line\n' > "$out/right/edited"
mkdir -p "$out/left/tree" "$out/right/tree" || exit 1
cp "$out/left/source" "$out/left/tree/source"
cp "$out/left/source" "$out/right/tree/copy"
printf 'changed source\nsecond line\n' > "$out/right/tree/source"
printf 'same source\nchanged line\n' > "$out/right/tree/edited"
check 'no-index identical files with copy option' diff --no-index -C "$out/left/source" "$out/right/copy"
check 'no-index edited files with copy option' diff --no-index -C "$out/left/source" "$out/right/edited"
check 'no-index directory copy detection' diff --no-index -C --find-copies-harder "$out/left/tree" "$out/right/tree"
check 'no-index directory copy raw output' diff --no-index -C --find-copies-harder --raw "$out/left/tree" "$out/right/tree"
check 'no-index directory copy summary' diff --no-index -C --find-copies-harder --summary "$out/left/tree" "$out/right/tree"
check 'no-index invalid threshold error' diff --no-index --find-copies=invalid "$out/left/source" "$out/right/edited"
check 'diff invalid copy threshold error' diff --find-copies=invalid "$base" "$copies"
check 'diff malformed short copy threshold error' diff -C=1 "$base" "$copies"
check 'diff malformed copy threshold digits error' diff -C0.5.5 "$base" "$copies"
check 'diff malformed B threshold error' diff -B/nope -C "$base" "$copies"
check 'diff malformed B threshold cluster error' diff -B30/50/ -C "$base" "$copies"
check 'diff malformed option cluster error' diff -CqZ "$base" "$copies"

printf 'diff-copies: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
