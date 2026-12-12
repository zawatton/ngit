#!/bin/sh
# Compare reversed diff output byte for byte with Git.
# Usage: TMPDIR=/outside/repository sh test/diff-reverse.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d) || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$HOME" "$XDG_CONFIG_HOME" "$out/repo" "$out/outside" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit" repo="$out/repo"
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "diff-reverse: $out is inside a repository; set TMPDIR elsewhere"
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
    diff -u "$out/go" "$out/no" | head -40 || :
    diff -u "$out/ge" "$out/ne" | head -20 || :
    cmp "$out/go" "$out/no" || :
    cmp "$out/ge" "$out/ne" || :
  fi
}
check_stdin() {
  label=$1; input=$2; shift 2
  git "$@" <"$input" >"$out/go" 2>"$out/ge"; gr=$?
  "$ngit" "$@" <"$input" >"$out/no" 2>"$out/ne"; nr=$?
  if [ "$gr" = "$nr" ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1))
    printf 'FAIL %s (exit %s/%s)\n' "$label" "$gr" "$nr"
    diff -u "$out/go" "$out/no" | head -40 || :
    diff -u "$out/ge" "$out/ne" | head -20 || :
  fi
}

git init -q -b main "$repo" && cd "$repo" || exit 1
tab=$(printf 'tab\tname')
newline=$(printf 'line\nbreak')
quote='double"quote'
nonascii=$(printf 'caf\303\251')
for path in plain "$tab" "$newline" "$quote" "$nonascii"; do
  printf 'old line\n' >"$path" || exit 1
done
printf 'binary\000old\377\n' >binary
: >empty
mkdir tree && printf 'old nested\n' >tree/child || exit 1
python3 - "$out/delta.bin" <<'PY'
import random, sys
rng = random.Random(67123)
data = bytearray(rng.randbytes(65536))
data[100:104] = b"\0bin"
open(sys.argv[1], "wb").write(data)
PY
cp "$out/delta.bin" delta.bin || exit 1
git add -A && git commit -qm base || exit 1
base=$(git rev-parse HEAD) || exit 1

printf 'new line\nextra\n' >plain
printf 'new line\n' >"$tab"
printf 'new line\n' >"$newline"
printf 'new line\n' >"$quote"
printf 'new line\n' >"$nonascii"
printf 'binary\000new\376\n' >binary
python3 - delta.bin <<'PY'
import sys
path = sys.argv[1]
data = bytearray(open(path, "rb").read())
data[32760:32772] = b"changed-bytes"
open(path, "wb").write(data)
PY
git mv tree/child tree/renamed || exit 1
chmod +x empty || exit 1
printf 'staged change\n' >staged
git add -A || exit 1
printf 'work tree change\n' >>plain
for args in \
  '-R --raw' '-R --raw --abbrev=4' '-R --raw --no-abbrev' '-R --name-only' \
  '-R --name-status' '-R --numstat' '-R --stat' '-R --shortstat' '-R --summary' \
  '-R -p' '-R --binary' '-R --patch-with-raw' '-R --raw --numstat --stat --shortstat --summary -p' \
  '-R --no-renames --raw' '-R -M50% --raw' '-R --raw --exit-code' '-R --quiet --raw' \
  '-R -U1' '-pR' '-Rp' '-RU1' '-Rz' '-sR'; do
  # Intentional word splitting passes options as separate arguments.
  # shellcheck disable=SC2086
  check "work tree $args" diff $args
done
check 'reverse index to work tree' diff -R --raw HEAD
check 'reverse staged patch' diff -R --cached -p
for format in --raw --name-only --name-status --numstat --stat --shortstat --summary -p; do
  check "reverse cached $format" diff -R --cached "$format"
done
git commit -qm staged-change || exit 1
side=$(git commit-tree 'HEAD^{tree}' -p "$base" -m side) || exit 1
check 'reverse tree pair' diff -R --raw -p "$base" HEAD
check 'reverse A B commit pair' diff -R --summary "$base" HEAD
check 'reverse two-dot range' diff -R --stat "$base..HEAD"
check 'reverse divergent symmetric range' diff -R --numstat "$side...HEAD"
check 'reverse special paths in tree pair' diff -R --raw -p "$base" HEAD -- "$tab" "$newline" "$quote" "$nonascii"
check 'reverse color output' diff -R --color=always --raw --stat -p "$base" HEAD -- plain binary
check 'reverse relative output' -C tree diff -R --relative --raw -p "$base" HEAD
check 'reverse explicit relative prefix' diff -R --relative=tree --summary "$base" HEAD
check 'reverse binary delta patch' diff -R --binary -p "$base" HEAD -- delta.bin
git diff -R --binary -p "$base" HEAD -- delta.bin >"$out/delta-patch" 2>"$out/delta-error" || exit 1
if grep -q '^delta ' "$out/delta-patch"; then pass=$((pass + 1));
else fail=$((fail + 1)); echo 'FAIL reverse binary delta payload: Git did not emit a delta block'; fi

# Both regular-file to symlink and symlink to regular-file transitions.
printf 'regular target\n' >kind && git add kind && git commit -qm kind-base || exit 1
rm kind && ln -s target kind && git add -A || exit 1
check 'reverse regular to symlink raw and patch' diff -R --cached --raw -p -- kind
git commit -qm kind-link || exit 1
rm kind && printf 'regular again\n' >kind && git add -A || exit 1
check 'reverse symlink to regular raw and patch' diff -R --cached --raw -p -- kind

mkdir "$out/unmerged" || exit 1
git init -q -b main "$out/unmerged" && cd "$out/unmerged" || exit 1
printf 'base\n' >conflict && git add conflict && git commit -qm base || exit 1
ancestor=$(printf 'base\n' | git hash-object -w --stdin) || exit 1
ours=$(printf 'ours\n' | git hash-object -w --stdin) || exit 1
theirs=$(printf 'theirs\n' | git hash-object -w --stdin) || exit 1
printf 'merged\n' >conflict || exit 1
printf '100644 %s 1\tconflict\000100644 %s 2\tconflict\000100644 %s 3\tconflict\000' \
  "$ancestor" "$ours" "$theirs" | git update-index -z --index-info || exit 1
check 'reverse unmerged combined patch unchanged' diff -R -- conflict
check 'reverse unmerged raw and numstat' diff -R --raw --numstat -p -- conflict
check 'reverse unmerged name status' diff -R --name-status -- conflict
check 'reverse cached unmerged raw' diff -R --cached --raw -- conflict
check 'reverse cached unmerged patch' diff -R --cached -p -- conflict
cd "$repo" || exit 1

git rm -q -f empty || exit 1
printf 'new file\n' >added && git add added || exit 1
printf 'intent\n' >intent && git add -N intent || exit 1
for args in '--raw --no-abbrev' '--raw -M' '--raw --no-renames' '--numstat' '--summary -p'; do
  # shellcheck disable=SC2086
  check "reverse add/delete/intent $args" diff -R $args
done

printf 'rename payload\n' >rename-old && git add rename-old && git commit -qm rename-base || exit 1
git mv rename-old rename-new && git add -A || exit 1
check 'reverse rename raw' diff -R -M50% --raw --no-abbrev
check 'reverse rename patch and summary' diff -R -M50% --summary -p
check 'reverse rename disabled' diff -R --no-renames --raw

printf 'left bytes\n' >left
printf 'right bytes\n' >"$out/outside/right"
for args in '--raw' '--raw --no-abbrev' '--name-only' '--name-status' '--numstat' '--stat' '--shortstat' '-p' '--binary' '-M50% --raw' '--no-renames --raw' '-pR' '-Rz'; do
  # shellcheck disable=SC2086
  check "no-index files $args" diff --no-index -R $args -- left "$out/outside/right"
done
mkdir left-dir right-dir || exit 1
mkdir -p left-dir/x || exit 1
printf 'nested left\n' >left-dir/x/y
printf 'nested right\n' >right-dir/x
check 'no-index recursive traversal keeps pair order' diff --no-index -R --raw -- left-dir right-dir
check 'no-index reverse binary patch' diff --no-index -R --binary -p -- binary "$out/outside/right"
check 'no-index raw summary' diff --no-index -R -z --raw --summary -- left "$out/outside/right"
check 'no-index reverse deletion' diff --no-index -R --raw -p -- left /dev/null
check 'no-index reverse addition' diff --no-index -R --name-status -- /dev/null left
printf 'regular bytes\n' >type-regular && ln -s type-target type-symlink || exit 1
check 'no-index reverse regular and symlink type change' diff --no-index -R --raw -p -- type-regular type-symlink
printf 'stdin bytes\n' >"$out/stdin"
printf 'right bytes\n' >stdin-right
check_stdin 'no-index reverse stdin first' "$out/stdin" diff --no-index -R -p -- - stdin-right
check_stdin 'no-index reverse stdin second' "$out/stdin" diff --no-index -R --raw -- stdin-right -

# A low-similarity intent-to-add rename needs work-tree bytes after diffcore.
mkdir "$out/ita-rename" || exit 1
git init -q -b main "$out/ita-rename" && cd "$out/ita-rename" || exit 1
seq 11 80 >source && git add source && git commit -qm base || exit 1
mv source destination || exit 1
printf 'append one\nappend two\n' >>destination
git add -N destination || exit 1
for args in '-M50% --raw' '-M50% --raw --no-abbrev' '-M50% --numstat' '-M50% --stat' '-M50% -p' '-M50% --summary -p'; do
  # Intentional word splitting passes options as separate arguments.
  # shellcheck disable=SC2086
  check "reverse inexact intent rename $args" diff -R $args
done

cd "$out/outside" || exit 1
printf 'outside left\n' >left && printf 'outside right\n' >right || exit 1
check 'no-index outside repository reverse patch' diff --no-index -R -p -- left right
check 'no-index outside repository reverse raw' diff --no-index -R --raw -- left right
printf 'diff-reverse: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
