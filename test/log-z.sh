#!/bin/sh
# Compare Git and ngit log/show/ls-tree NUL output byte for byte.
# Usage: TMPDIR=/outside/repository sh test/log-z.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d) || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$HOME" "$XDG_CONFIG_HOME" "$out/repo" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit" repo="$out/repo"
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "log-z: $out is inside a repository; set TMPDIR elsewhere"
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
tab=$(printf 'tab\tfile'); newline=$(printf 'line\nbreak'); quote='double"quote'
backslash='back\slash'; nonascii=$(printf 'caf\303\251')
git init -q -b main "$repo" && cd "$repo" || exit 1
mkdir sub || exit 1
for path in "$tab" "$newline" "$quote" "$backslash" "$nonascii" "sub/$tab"; do
  printf 'old contents\n' > "$path" || exit 1
done
printf 'rename payload\n' > "sub/old-$quote"
printf 'binary\000old\377\n' > "bin-$nonascii"
git add -A && git commit -qm base || exit 1
base=$(git rev-parse HEAD) || exit 1
git tag -a -m annotated annotated "$base" || exit 1
git switch -qc side || exit 1
printf 'side\n' > side && git add side && \
  GIT_AUTHOR_DATE="1700000010 +0000" GIT_COMMITTER_DATE="1700000010 +0000" git commit -qm side || exit 1
git switch -q main || exit 1
check 'ls-tree NUL full records' ls-tree -z HEAD
for args in '-r -z' '-t -z' '-rtz' '-rz' '-zr' '--name-only -z' '--name-status -z' \
  '--full-name -z' '--full-tree -z'; do
  # Intentional splitting passes separate options.
  # shellcheck disable=SC2086
  check "ls-tree $args" ls-tree $args HEAD
done
check 'ls-tree recursive subdirectory path' ls-tree -rz HEAD -- sub
check 'ls-tree subdirectory prefix' -C "$repo/sub" ls-tree -rz HEAD
check 'ls-tree subdirectory full-name' ls-tree -rz --full-name HEAD -- sub
check 'ls-tree subdirectory full-tree' ls-tree -rz --full-tree HEAD -- sub
check 'ls-tree literal special path' ls-tree -z HEAD -- "$tab"
for args in '-z' '--oneline -z' '--format=%H:%s -z' '--pretty=format:%H:%s -z' \
  '--format=tformat:%H:%s -z' '--pretty=short -z' '--pretty=medium -z' \
  '--pretty=full -z' '--pretty=fuller -z' '--pretty=raw -z' '--name-only -z' '--name-status -z' \
  '--numstat -z' '--stat -z' '-p -z' '-p --stat -z' '-p --name-status -z' \
  '--graph --oneline -z'; do
  # shellcheck disable=SC2086
  check "log $args" log $args -3
done
check 'log literal format with space' log --format='%H %s' -z -3
for args in '--oneline -z' '--format=%H:%s -z' '--pretty=format:%H:%s -z' \
  '--format=tformat:%H:%s -z' '--name-only -z' '--name-status -z' \
  '--numstat -z' '--stat -z' '-p -z' '-p --stat -z' '-p --name-status -z'; do
  # shellcheck disable=SC2086
  check "show commit $args" show $args HEAD
done
check 'show literal format with space' show --format='%H %s' -z HEAD
check 'show annotated tag with NUL' show -z annotated
check 'show tree with NUL' show -z 'HEAD^{tree}'
check 'show blob with NUL' show -z "$base:$tab"
check 'show binary blob bytes unchanged' show -z "$base:bin-$nonascii"
check 'show mixed ordered objects' show -z "$base" "$base:$tab" "$base^{tree}" annotated
check 'show name-only commit' show -z --name-only "$base"
for path in "$tab" "$newline" "$quote" "$backslash" "$nonascii" "sub/$tab"; do
  printf 'new contents\n' > "$path" || exit 1
done
git mv "sub/old-$quote" "sub/new-$newline" || exit 1
printf 'binary\000new\376\n' > "bin-$nonascii"
git add -A && GIT_AUTHOR_DATE="1700000020 +0000" GIT_COMMITTER_DATE="1700000020 +0000" \
  git commit -qm change || exit 1
change=$(git rev-parse HEAD) || exit 1
check 'log rename status on change commit' log -z --name-status -M -1 "$change"
check 'log rename numstat on change commit' log -z --numstat -M -1 "$change"
GIT_AUTHOR_DATE="1700000030 +0000" GIT_COMMITTER_DATE="1700000030 +0000" \
  git merge -qm merge side || exit 1
for args in '--format=%H:%s -z --name-only' '--format=%H:%s -z --name-status' \
  '--format=%H:%s -z --numstat' '--format=%H:%s -z --stat' '-p -z' \
  '-p --stat -z' '-p --name-status -z' '-m -z --name-status' \
  '--first-parent -z --numstat' '--graph --format=%s -z --name-only' \
  '--graph --oneline -z' '--graph -z --numstat' '--graph -z --name-status'; do
  # shellcheck disable=SC2086
  check "log changed $args" log $args HEAD -- "$tab"
done
check 'log rename record with path' log -z --name-status -M -1 "$change" -- "sub/new-$newline"
check 'log follow renamed path' log --follow -z --name-status HEAD -- "sub/new-$newline"
check 'log first-parent merge history' log --first-parent -z --oneline HEAD
check 'log merge with per-parent diffs' log -m -z --name-status HEAD
check 'log zero limit with NUL' log -z -n0
check 'log graph merge history' log --graph --oneline -z HEAD
check 'log graph with NUL name-status' log --graph --pretty=format:%s -z --name-status HEAD
check 'log root commit' log --root -z --name-status "$base"
check 'log limit one commit' log -1 -z --oneline HEAD
check 'show changed commit with NUL' show -z --name-only HEAD
check 'log pathspec with special bytes' log -z --name-only HEAD -- "$newline" "$tab" "$nonascii"
for args in '-pz' '-zp' '-sz' '-1z'; do
  # shellcheck disable=SC2086
  check "log short option cluster $args" log $args
done
check 'log show short option cluster' show -pz HEAD
check 'log -pz with a commit limit' log -pz -1
check 'show short option cluster with no patch' show -sz HEAD
check 'show short option cluster defaults to HEAD' show -sz
check 'show invalid object error' show deadbeefdeadbeefdeadbeefdeadbeefdeadbeef
printf 'log-z: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
