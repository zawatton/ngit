#!/bin/sh
# Byte-for-byte regression comparisons for the Git 2.47.3 compatibility fixes.
# Usage: TMPDIR=/outside/repository sh test/compat-fixes.sh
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
  echo "compat-fixes: $out is inside a repository; set TMPDIR elsewhere"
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
    if [ -s "$out/ne" ]; then sed -n '1,8p' "$out/ne"; fi
  fi
}

git init -q -b main "$repo" && cd "$repo" || exit 1
mkdir -p sub || exit 1
printf 'alpha\n' > alpha
printf 'old line\n' > sub/old
printf 'stable\n' > keep
for file in sim20 sim30 sim50; do
  prefix=${file#sim}
  for number in 0 1 2 3 4 5 6 7 8 9; do printf 'a%s-%02d\n' "$prefix" "$number"; done >"$file"
done
git add -A && git commit -qm base || exit 1
base=$(git rev-parse HEAD) || exit 1
blob=$(git rev-parse "$base:alpha") || exit 1
tree=$(git rev-parse "$base^{tree}") || exit 1
git tag -a -m tree-tag tree-tag "$tree" || exit 1
git tag -a -m commit-tag commit-tag "$base" || exit 1

# Git's cmd_ls_tree rejects every distinct pair of output modes in parse order.
modes='--name-only --name-status --object-only --long'
for first in $modes; do
  for second in $modes; do
    [ "$first" = "$second" ] && continue
    check "ls-tree rejected pair $first $second" ls-tree "$first" "$second" HEAD
  done
done
for mode in '--name-only' '--name-status' '--object-only' '--long'; do
  check "ls-tree format conflict --format first then $mode" ls-tree '--format=%(path)' "$mode" HEAD
  check "ls-tree format conflict $mode first" ls-tree "$mode" '--format=%(path)' HEAD
done
for first in '-l'; do
  for second in '--name-only' '--name-status' '--object-only'; do
    check "ls-tree rejected pair $first $second" ls-tree "$first" "$second" HEAD
    check "ls-tree rejected pair $second $first" ls-tree "$second" "$first" HEAD
  done
done
check 'ls-tree repeated equivalent long modes' ls-tree -l --long HEAD
check 'ls-tree missing revision' ls-tree does-not-exist
check 'ls-tree blob revision' ls-tree "$blob"
check 'ls-tree tag to tree' ls-tree tree-tag
check 'ls-tree missing tree path revision' ls-tree HEAD:missing
check 'ls-tree missing parent revision' ls-tree HEAD^9999
check 'ls-tree zero object ID' ls-tree 0000000000000000000000000000000000000000

# Construct two valid blob objects with the same four-digit short object name.
python3 - <<'COLLISION' || exit 1
import hashlib
seen = {}
for number in range(100000):
    payload = ('compat collision %d\n' % number).encode()
    oid = hashlib.sha1(b'blob ' + str(len(payload)).encode() + b'\0' + payload).hexdigest()
    if oid[:4] in seen:
        open('collision-a', 'wb').write(seen[oid[:4]])
        open('collision-b', 'wb').write(payload)
        break
    seen[oid[:4]] = payload
else:
    raise SystemExit('could not construct four-digit object collision')
COLLISION
git add collision-a collision-b && git commit -qm collision || exit 1
ambiguous=$(git rev-parse HEAD:collision-a | cut -c1-4) || exit 1
check 'ls-tree ambiguous short object id' ls-tree "$ambiguous"
mixed=$(printf '%s' "$base" | cut -c1-4) || exit 1
python3 - "$mixed" <<'MIXED' || exit 1
import hashlib, sys
prefix = sys.argv[1]
for number in range(1000000):
    payload = ('commit collision %d\n' % number).encode()
    oid = hashlib.sha1(b'blob ' + str(len(payload)).encode() + b'\0' + payload).hexdigest()
    if oid.startswith(prefix):
        with open('collision-commit', 'wb') as stream:
            stream.write(payload)
        break
else:
    raise SystemExit('could not construct a commit/blob collision')
MIXED
git add collision-commit && git commit -qm mixed-collision || exit 1
check 'ls-tree mixed commit and blob short id' ls-tree "$mixed"

# Full object IDs, raw output, graph output and similarity thresholds share
# the same deterministic commit graph and fixture payloads.
printf 'new line\n' > sub/new
git rm -q sub/old && git add sub/new && git commit -qm rename || exit 1
# Create line based similarity scores of 20, 30 and 50 percent. These
# distinguish the 3%, 30% and 50% (-M.5) cutoffs in diffcore-rename.c.
git mv sim20 sim20-new
git mv sim30 sim30-new
git mv sim50 sim50-new
for number in 0 1; do printf 'a20-%02d\n' "$number"; done >sim20-new
for number in 20 21 22 23 24 25 26 27; do printf 'b20-%02d\n' "$number"; done >>sim20-new
for number in 0 1 2; do printf 'a30-%02d\n' "$number"; done >sim30-new
for number in 30 31 32 33 34 35 36; do printf 'b30-%02d\n' "$number"; done >>sim30-new
for number in 0 1 2 3 4; do printf 'a50-%02d\n' "$number"; done >sim50-new
for number in 50 51 52 53 54; do printf 'b50-%02d\n' "$number"; done >>sim50-new
git add -A && git commit -qm thresholds || exit 1
head=$(git rev-parse HEAD) || exit 1
for mode in '-p' '--stat' '--name-status'; do
  check "log $mode full-index" log --full-index "$mode" -1 "$head"
  check "log $mode full-index plus abbrev" log --full-index --abbrev=5 "$mode" -1 "$head"
  check "show $mode full-index" show --full-index "$mode" "$head"
  check "show $mode full-index plus abbrev" show --full-index --abbrev=5 "$mode" "$head"
done
check 'log patch full-index oneline with nondefault abbrev' log -p --oneline --full-index --abbrev=5 -1 "$head"
check 'show full-index oneline with nondefault abbrev' show --oneline --full-index --abbrev=5 "$head"
check 'log patch raw full index' log --full-index --raw -p -1 "$head"
check 'log patch raw abbreviated full index' log --full-index --abbrev=5 --raw -p -1 "$head"
check 'log raw bare abbrev full index' log --full-index --abbrev --raw -p -1 "$head"
check 'log patch explicit abbrev' log -p --abbrev=5 -1 "$head"
check 'show raw full index' show --full-index --raw "$head"
check 'show raw abbreviated full index' show --full-index --abbrev=5 --raw "$head"
check 'show full-index bare abbrev' show --full-index --abbrev "$head"
check 'show patch explicit abbrev' show -p --abbrev=5 "$head"
for args in '--graph HEAD' '--graph' '--graph --oneline HEAD' '--graph -s HEAD' '--graph -s' \
  '--graph -p HEAD' '--graph --raw HEAD' '--graph --reverse HEAD' \
  '--graph --all' '--graph -1 --no-walk'; do
  # Intentional splitting passes separate options.
  # shellcheck disable=SC2086
  check "show $args" show $args
done
check 'show graph no-walk then count' show --graph --no-walk -1 HEAD
check 'show graph explicit walk' show --do-walk --graph HEAD
check 'show graph explicit walk and suppress patch' show --do-walk --graph -s HEAD
check 'show graph max-count establishes walk' show --graph -n 1 HEAD
check 'show graph no-walk then do-walk' show --graph --no-walk --do-walk HEAD
for threshold in '-M30%' '-M30' '-M3' '-M.5' '--find-renames=30%'; do
  check "diff threshold $threshold" diff "$threshold" "$base" "$head"
  for mode in '-p' '--stat' '--name-status'; do
    check "log threshold $threshold $mode" log "$threshold" "$mode" -1 "$head"
  done
  check "show threshold $threshold patch" show "$threshold" "$head"
  check "show threshold $threshold name status" show "$threshold" --name-status "$head"
done

printf 'compat-fixes: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
