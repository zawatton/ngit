#!/bin/sh
# Compare core.abbrev handling across diff, log, and rev-parse.
# Usage: sh test/diff-abbrev.sh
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
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "diff-abbrev: $out is inside a repository; set TMPDIR elsewhere"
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

mkdir -p "$repo/dir" "$outside" || exit 1
git init -q -b main "$repo" || exit 1
cd "$repo" || exit 1
printf 'base\n' > tracked.txt
printf 'old\n' > dir/changed.txt
printf 'remove me\n' > deleted.txt
git add -A && git commit -qm base || exit 1
printf 'second commit\n' > tracked.txt
printf 'second\n' > dir/changed.txt
printf 'collision-fixture-137\n' > collide-a.txt
printf 'collision-fixture-313\n' > collide-b.txt
git add -A && git commit -qm second || exit 1
printf 'new work tree content\n' > tracked.txt
printf 'new\n' > dir/changed.txt
printf 'intent to add\n' > intent.txt
printf 'staged addition\n' > staged.txt
git add staged.txt || exit 1
rm deleted.txt || exit 1
printf 'left\n' > left.txt
printf 'right\n' > "$outside/right.txt"
git add -N intent.txt || exit 1

# Run each value through the core output paths from command, repository, and
# global config. The matrix covers boolean, empty, numeric, and invalid values.
values='unset auto no off false true empty 4 5 12 40 41 3 0 abc 100'
for source in command repo global; do
  for value in $values; do
    config_value=$value
    [ "$config_value" = empty ] && config_value=
    case $source:$value in
      *:unset) git config --local --unset core.abbrev 2>/dev/null || :; git config --global --unset core.abbrev 2>/dev/null || :; set= ;;
      command:*) git config --local --unset core.abbrev 2>/dev/null || :; git config --global --unset core.abbrev 2>/dev/null || :; set="-c core.abbrev=$config_value" ;;
      repo:*) git config --local core.abbrev "$config_value" || exit 1; git config --global --unset core.abbrev 2>/dev/null || :; set= ;;
      global:*) git config --local --unset core.abbrev 2>/dev/null || :; git config --global core.abbrev "$config_value" || exit 1; set= ;;
    esac
    check "$source=$value worktree diff" $set diff
    check "$source=$value cached diff" $set diff --cached
    check "$source=$value two-tree diff" $set diff HEAD~1 HEAD
    check "$source=$value diff stat" $set diff --stat
    check "$source=$value log oneline" $set log --oneline -2
    check "$source=$value log %h" $set log --format=%h -2
    check "$source=$value rev-parse short" $set rev-parse --short HEAD
    check "$source=$value in-repo no-index" $set diff --no-index left.txt "$outside/right.txt"
    if [ "$source" != repo ]; then
      cd "$outside" || exit 1
      check "$source=$value outside no-index" $set diff --no-index right.txt /dev/null
      cd "$repo" || exit 1
    fi
  done
done
git config --local --unset core.abbrev 2>/dev/null || :
git config --global --unset core.abbrev 2>/dev/null || :

# Command-line config overrides repository config, which overrides global.
git config --global core.abbrev 5 || exit 1
git config --local core.abbrev 12 || exit 1
check 'repository beats global diff' diff
check 'repository beats global log' log --oneline -2
check 'command beats repository and global' -c core.abbrev=4 diff
git config --local --unset core.abbrev || exit 1
check 'global config diff' diff
check 'global config log' log --oneline -2
git config --global --unset core.abbrev || exit 1

# The pair has colliding four-character SHA-1 blob prefixes (0754), so Git
# must extend the abbreviation when both objects appear in a single diff.
check 'four-character collision in two-tree diff' -c core.abbrev=4 diff HEAD~1 HEAD

# Later command config wins over valid earlier values, while an invalid earlier
# value still makes Git report the malformed config before the later value.
check 'later command config wins' -c core.abbrev=12 -c core.abbrev=4 diff
check 'earlier invalid command config errors' -c core.abbrev=abc -c core.abbrev=12 diff

# A staged conflict emits a combined diff and has three abbreviated blob IDs.
combined="$out/combined"
git init -q -b main "$combined" || exit 1
base=$(printf 'base\n' | git -C "$combined" hash-object -w --stdin) || exit 1
ours=$(printf 'ours\n' | git -C "$combined" hash-object -w --stdin) || exit 1
theirs=$(printf 'theirs\n' | git -C "$combined" hash-object -w --stdin) || exit 1
printf 'resolved\n' > "$combined/conflict"
printf '100644 %s 1\tconflict\n100644 %s 2\tconflict\n100644 %s 3\tconflict\n' "$base" "$ours" "$theirs" | git -C "$combined" update-index --index-info || exit 1
cd "$combined" || exit 1
for value in 4 12 no 41 100; do
  check "combined diff core.abbrev=$value" -c "core.abbrev=$value" diff -- conflict
done

# The absent-side all-zero object ID is also extended when a real blob shares
# its first five digits.
cd "$repo" || exit 1
printf 'null collision 148586\n' > null-collision.txt
git add null-collision.txt || exit 1
check 'null-id collision cached diff' -c core.abbrev=4 diff --cached -- null-collision.txt

# An intent-to-add entry, unstaged deletion/modification and staged addition
# exercise the separate work-tree and cached diff paths.
cd "$repo" || exit 1
check 'unset work tree diff' diff
check 'unset cached diff' diff --cached
check 'unset two-tree diff' diff HEAD~1 HEAD

# Other users of the shared default width.
for v in 4 12 no; do
  check "blame core.abbrev=$v" -c core.abbrev=$v blame -L1,2 -- "$(git ls-files | head -1)"
  check "describe core.abbrev=$v" -c core.abbrev=$v describe --always
  check "branch -v core.abbrev=$v" -c core.abbrev=$v branch -v
done
check 'blame unset' blame -L1,2 -- "$(git ls-files | head -1)"

# --no-index has both repository-aware and truly outside-repository paths.
cd "$outside" || exit 1
check 'no-index outside repository' -c core.abbrev=4 diff --no-index right.txt /dev/null

echo "diff-abbrev: $pass passed, $fail failed"
[ "$fail" -eq 0 ]
