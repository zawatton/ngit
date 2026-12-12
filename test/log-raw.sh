#!/bin/sh
# Compare log/show --raw and --patch-with-raw output byte for byte with Git.
# Usage: TMPDIR=/outside/repository sh test/log-raw.sh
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
  echo "log-raw: $out is inside a repository; set TMPDIR elsewhere"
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

tab=$(printf 'tab\tfile'); newline=$(printf 'line\nbreak')
quote='double"quote'; nonascii=$(printf 'caf\303\251-雪')
git init -q -b main "$repo" && cd "$repo" || exit 1
for path in "$tab" "$newline" "$quote" "$nonascii"; do
  printf 'base contents\n' > "$path" || exit 1
done
printf 'base\n' > common.txt
git add -A && git commit -qm root || exit 1
root_commit=$(git rev-parse HEAD) || exit 1
git tag -a -m annotated annotated "$root_commit" || exit 1
printf 'changed contents\n' > "$tab"
printf 'changed contents\n' > "$newline"
printf 'changed contents\n' > "$quote"
printf 'changed contents\n' > "$nonascii"
printf 'added\n' > added.txt
git add -A && GIT_AUTHOR_DATE="1700000010 +0000" GIT_COMMITTER_DATE="1700000010 +0000" git commit -qm change || exit 1
change=$(git rev-parse HEAD) || exit 1
printf 'rename payload\n' > rename-source
git add rename-source && git commit -qm rename-source || exit 1
git mv rename-source rename-destination
git commit -qm rename-destination || exit 1
renamed=$(git rev-parse HEAD) || exit 1

# Ordinary commits exercise the header separator, raw record options, and path handling.
for args in '--raw -1' '--patch-with-raw -1' '--raw --oneline -3' \
  '--raw --format=%H:%s -3' '--raw --graph --oneline -3' \
  '--raw --abbrev=4 -3' '--raw --no-abbrev -3' '--raw --full-index -3' \
  '--raw --no-renames -3' '--raw -M -3' '--raw --stat -1' \
  '--raw --numstat -1' '--raw --name-status -1' '--raw -p -1' \
  '--patch-with-raw --stat -1' '--patch-with-raw --numstat -1' \
  '--patch-with-raw --name-status -1'; do
  # Intentional splitting passes options separately.
  # shellcheck disable=SC2086
  check "log $args" log $args
done
check 'log raw with NUL headers and paths' log --raw -z -3
check 'log patch-with-raw with NUL paths' log --patch-with-raw -z -1
check 'log graph oneline raw NUL newline path' log --graph --oneline --raw -z -3 -- "$newline"
check 'log pretty format raw separator' log --pretty=format:%s --raw -2
check 'log raw special pathspecs' log --raw -1 -- "$tab" "$newline" "$quote" "$nonascii"
check 'log raw root commit' log --root --raw "$root_commit"
check 'log raw explicit root commit' log --raw "$root_commit" -- "$tab"
check 'log raw rename detection' log --raw -M "$renamed"
check 'log raw rename disabled' log --raw --no-renames "$renamed"
check 'log raw special names NUL pathspec' log --raw -z HEAD -- "$tab" "$newline" "$nonascii"
check 'log oneline patch-with-raw full index' log --oneline --patch-with-raw --full-index "$change"
check 'log oneline patch-with-raw no abbrev' log --oneline --patch-with-raw --no-abbrev "$change"
check 'log oneline patch-with-raw abbrev four' log --oneline --patch-with-raw --abbrev=4 "$change"

# A manually resolved conflict creates a real merge whose resolution differs from both parents,
# so Git emits combined raw records for the merge commit.
git switch -qc side "$root_commit" || exit 1
printf 'side common\n' > common.txt
git add common.txt && GIT_AUTHOR_DATE="1700000020 +0000" GIT_COMMITTER_DATE="1700000020 +0000" git commit -qm side || exit 1
git switch -q main || exit 1
printf 'main common\n' > common.txt
git add common.txt && GIT_AUTHOR_DATE="1700000030 +0000" GIT_COMMITTER_DATE="1700000030 +0000" git commit -qm main-side || exit 1
if git merge --no-commit side >/dev/null 2>&1; then
  echo 'expected merge conflict did not occur' >&2; exit 1
fi
mv common.txt "$tab" || exit 1
printf 'resolved differently from both parents\n' > "$tab"
git add -A && GIT_AUTHOR_DATE="1700000040 +0000" GIT_COMMITTER_DATE="1700000040 +0000" git commit -qm merge || exit 1
merge=$(git rev-parse HEAD) || exit 1
check 'log default merge has no raw diff' log --raw -1 "$merge"
check 'log merge per-parent raw diffs' log -m --raw "$merge"
check 'log merge first-parent raw history' log --first-parent --raw -3 "$merge"
check 'log merge combined raw' log -c --raw "$merge"
check 'log merge combined raw alias' log --cc --raw "$merge"
check 'log merge raw with abbreviated merge header' log --cc --raw --abbrev=4 -1 "$merge"
check 'log merge combined raw with patch' log -c --patch-with-raw "$merge"
check 'log merge combined raw NUL records' log --cc --raw -z "$merge"
check 'log merge combined patch-with-raw oneline NUL' log --cc --patch-with-raw --oneline -z "$merge"
check 'log merge combined patch-with-raw graph oneline NUL' log --cc --patch-with-raw --graph --oneline -z "$merge"
check 'log merge combined patch-with-raw full-index and abbrev' log --cc --patch-with-raw --full-index --abbrev=4 --oneline "$merge"
check 'log merge combined raw numstat' log --cc --raw --numstat "$merge"
check 'log merge combined raw stat' log --cc --raw --stat "$merge"
check 'log merge combined raw exotic path' log --cc --raw "$merge" -- "$tab"
check 'log merge combined raw exotic NUL path' log --cc --raw -z "$merge" -- "$tab"
check 'log merge raw pathspec' log -m --raw "$merge" -- "$tab"
check 'log merge per-parent and name-status' log -m --raw --name-status "$merge"
check 'log raw name-status patch precedence' log --raw --name-status -p "$change"

for args in '--raw' '--patch-with-raw' '--raw --stat' '--raw --numstat' \
  '--raw --name-status' '--raw -p' '--patch-with-raw --stat' \
  '--patch-with-raw --name-status' '-c --raw' '--cc --raw' '-m --raw' \
  '--raw -z' '--raw --oneline' '--raw --format=%H:%s' '--raw --graph --oneline'; do
  # shellcheck disable=SC2086
  check "show commit $args" show $args "$change"
done
check 'show merge default raw' show --raw "$merge"
check 'show merge combined raw' show --cc --raw "$merge"
check 'show merge per-parent raw' show -m --raw "$merge"
check 'show merge combined patch-with-raw' show -c --patch-with-raw "$merge"
check 'show merge with NUL records' show --raw -z "$merge"
check 'show raw abbreviation width' show --raw --abbrev=4 "$change"
check 'show raw no abbreviation' show --raw --no-abbrev "$change"
check 'show raw full index' show --raw --full-index "$change"
check 'show annotated tag raw' show --raw annotated
check 'show mixed tag and commit with NUL' show --raw -z annotated "$change"
check 'show multiple commits raw' show --raw "$root_commit" "$change" "$merge"
check 'show mixed tag commit and tree raw' show --raw annotated "$change" "$root_commit^{tree}"
check 'show special path commit raw NUL' show --raw -z "$change"
check 'show special path commit raw pathspec' show --raw "$change" -- "$tab" "$newline" "$nonascii"
printf 'log-raw: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
