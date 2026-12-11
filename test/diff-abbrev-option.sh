#!/bin/sh
# Compare diff's --abbrev option parsing and object-name output with Git.
# Usage: sh test/diff-abbrev-option.sh
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d) || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$HOME" "$XDG_CONFIG_HOME" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit"
repo="$out/repo"
outside="$out/outside"
vt12=$(printf '\01312')
mkdir -p "$repo" "$outside" || exit 1
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "diff-abbrev-option: $out is inside a repository; set TMPDIR elsewhere"
  exit 1
fi
pass=0 fail=0
check() {
  label=$1; shift
  git "$@" > "$out/go" 2> "$out/ge"; gr=$?
  "$ngit" "$@" > "$out/no" 2> "$out/ne"; nr=$?
  if [ "$gr" = "$nr" ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL $label: $* (rc $gr/$nr)"
    diff "$out/go" "$out/no" | head -8
    diff "$out/ge" "$out/ne" | head -6
  fi
}

git init -q -b main "$repo" || exit 1
cd "$repo" || exit 1
printf 'base\n' > tracked.txt
printf 'old\n' > changed.txt
printf 'remove me\n' > deleted.txt
printf 'remove in tree range\n' > tree-deleted.txt
git add -A && git commit -qm base || exit 1
printf 'second commit\n' > tracked.txt
printf 'second\n' > changed.txt
printf 'collision-fixture-137\n' > collide-a.txt
printf 'collision-fixture-313\n' > collide-b.txt
rm tree-deleted.txt || exit 1
git add -A && git commit -qm second || exit 1
printf 'work tree edit\n' > tracked.txt
printf 'work tree change\n' > changed.txt
rm deleted.txt || exit 1
printf 'staged addition\n' > staged.txt
git add staged.txt || exit 1
printf 'intent to add\n' > intent.txt
git add -N intent.txt || exit 1
check 'two-word unknown token in repository' diff --abbrev 12
printf 'path named twelve\n' > 12
git add -N -- 12 || exit 1
check 'two-word numeric token as path' diff --abbrev 12
check 'two-word numeric token path fixture' diff --abbrev 12 -- 12
git tag 12 HEAD || exit 1
check 'two-word numeric token as tag and path' diff --abbrev 12
printf 'left\n' > left.txt
printf 'dash path\n' > --abbrev
git add -N -- --abbrev || exit 1
printf 'right\n' > "$outside/right.txt"

# Bare, numeric, invalid, and repeated spellings, plus option order.
for args in \
  'diff --abbrev' 'diff --abbrev=4' 'diff --abbrev=12' 'diff --abbrev=0' \
  'diff --abbrev=3' 'diff --abbrev=x' 'diff --abbrev=50' 'diff --no-abbrev' \
  'diff --no-abbrev=12' \
  'diff --abbrev=12 --no-abbrev' 'diff --no-abbrev --abbrev=12' \
  'diff --abbrev=4 --abbrev' \
  'diff --abbrev --cached' 'diff --abbrev=4 --cached' \
  'diff --abbrev=4 --' 'diff --abbrev=4 -- changed.txt' 'diff --abbrev=4 -- --abbrev' \
  'diff --abbrev=4 --stat' 'diff --abbrev=4 --name-only' \
  'diff --abbrev=+12' 'diff --abbrev=12xx' 'diff --abbrev=0xC' \
  'diff --abbrev=-1' 'diff --abbrev=4294967308' \
  'diff --abbrev=18446744073709551616'; do
  # Intentional shell word splitting gives check the individual Git arguments.
  # shellcheck disable=SC2086
  check "option $args" $args
done
check 'leading vertical tab numeric width' diff "--abbrev=$vt12"

# Zero object IDs on a staged addition, intent-to-add entry and work-tree
# deletion, plus a deletion in the two-tree range.
check 'cached addition' diff --abbrev=4 --cached -- staged.txt
check 'intent-to-add entry' diff --abbrev=4 -- intent.txt
check 'work tree deletion' diff --abbrev=4 -- deleted.txt
check 'two-tree addition and deletion' diff --abbrev=4 HEAD~1 HEAD

# Four-digit collision pair from test/diff-abbrev.sh. Git extends these
# abbreviated names to avoid collisions against the object database, so the
# explicit width must win over the configured width.
check 'four-character prefix collision' -c core.abbrev=12 diff --abbrev=4 HEAD~1 HEAD -- collide-a.txt collide-b.txt

# A valid explicit value overrides core.abbrev. Git validates malformed
# core.abbrev before parsing the diff option, so it still errors.
check 'command config then option' -c core.abbrev=12 diff --abbrev=5 HEAD~1 HEAD
check 'configured width with bare option' -c core.abbrev=12 diff --abbrev
check 'configured width with no-abbrev' -c core.abbrev=12 diff --no-abbrev
check 'invalid config with bare option' -c core.abbrev=abc diff --abbrev
check 'invalid config with numeric option' -c core.abbrev=abc diff --abbrev=12
check 'invalid config with name-only option' -c core.abbrev=abc diff --name-only --abbrev
check 'invalid config with two-word option' -c core.abbrev=x diff --abbrev 12
check 'invalid config with two-word option and path' -c core.abbrev=x diff --abbrev changed.txt
check 'two-word missing value and named path' diff --abbrev changed.txt
check 'two-word with explicit path separator' diff --abbrev 12 -- changed.txt

# --no-index both within a work tree and from outside it.
check 'in-repository no-index' diff --no-index --abbrev=4 left.txt "$outside/right.txt"
check 'in-repository no-index zero width' diff --no-index --abbrev=0 left.txt "$outside/right.txt"
check 'in-repository no-index negative width' diff --no-index --abbrev=-1 left.txt "$outside/right.txt"
check 'in-repository no-index malformed width' diff --no-index --abbrev=x left.txt "$outside/right.txt"
check 'in-repository no-index trailing junk width' diff --no-index --abbrev=12xx left.txt "$outside/right.txt"
check 'in-repository no-index capped width' diff --no-index --abbrev=50 left.txt "$outside/right.txt"
check 'in-repository no-index leading vertical tab width' diff --no-index "--abbrev=$vt12" left.txt "$outside/right.txt"
check 'in-repository no-index positive overflow width' diff --no-index --abbrev=18446744073709551616 left.txt "$outside/right.txt"
check 'in-repository no-index negative overflow width' diff --no-index --abbrev=-18446744073709551616 left.txt "$outside/right.txt"
check 'in-repository no-index invalid configured width' -c core.abbrev=3 diff --no-index --abbrev=4 left.txt "$outside/right.txt"
check 'no-index two-word abbreviation is usage' diff --no-index --abbrev 12 left.txt "$outside/right.txt"
check 'no-index invalid negated option' diff --no-index --no-abbrev=12 left.txt "$outside/right.txt"
check 'no-index no-abbrev reset' -c core.abbrev=12 diff --no-index --abbrev=5 --no-abbrev left.txt "$outside/right.txt"
cd "$outside" || exit 1
check 'two-word unknown token' diff --abbrev 12
check 'outside-repository no-index' diff --no-index --abbrev=4 right.txt /dev/null
check 'outside no-index zero width' diff --no-index --abbrev=0 right.txt /dev/null
check 'outside no-index negative width' diff --no-index --abbrev=-1 right.txt /dev/null
check 'outside no-index malformed width' diff --no-index --abbrev=x right.txt /dev/null
check 'outside no-index trailing junk width' diff --no-index --abbrev=12xx right.txt /dev/null
check 'outside no-index capped width' diff --no-index --abbrev=50 right.txt /dev/null
check 'outside no-index leading vertical tab width' diff --no-index "--abbrev=$vt12" right.txt /dev/null
check 'outside no-index positive overflow width' diff --no-index --abbrev=18446744073709551616 right.txt /dev/null
check 'outside no-index negative overflow width' diff --no-index --abbrev=-18446744073709551616 right.txt /dev/null
check 'outside no-index invalid configured width' -c core.abbrev=3 diff --no-index --abbrev=4 right.txt /dev/null
check 'outside no-index configured width' -c core.abbrev=12 diff --no-index --abbrev=12 right.txt /dev/null
cd "$repo" || exit 1

# A staged conflict is handled by plain working-tree `git diff`; --cc is not
# part of this option test. The fixture has the unmerged index stages only.
conflict="$out/conflict"
git init -q -b main "$conflict" || exit 1
base=$(printf 'base\n' | git -C "$conflict" hash-object -w --stdin) || exit 1
ours=$(printf 'ours\n' | git -C "$conflict" hash-object -w --stdin) || exit 1
theirs=$(printf 'theirs\n' | git -C "$conflict" hash-object -w --stdin) || exit 1
printf 'resolved\n' > "$conflict/conflict.txt"
printf '100644 %s 1\tconflict.txt\n100644 %s 2\tconflict.txt\n100644 %s 3\tconflict.txt\n' "$base" "$ours" "$theirs" |
  git -C "$conflict" update-index --index-info || exit 1
cd "$conflict" || exit 1
check 'unmerged working-tree diff' diff --abbrev=4 -- conflict.txt

echo "diff-abbrev-option: $pass passed, $fail failed"
[ "$fail" -eq 0 ]
