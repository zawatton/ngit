#!/bin/sh
# Compare abbreviated Git options with ngit, including stdout, stderr and status.
# Usage: TMPDIR=/outside/repository sh test/option-prefixes.sh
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
: > "$out/--" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit"
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "option-prefixes: $out is inside a repository; set TMPDIR elsewhere"
  exit 1
fi
repo="$out/repo"
git init -q -b main "$repo" && cd "$repo" || exit 1
mkdir sub || exit 1
printf 'alpha\n' > alpha || exit 1
printf 'beta\n' > sub/beta || exit 1
printf 'dash path\n' > --cach || exit 1
printf 'left side\n' > "$out/left" || exit 1
printf 'right side\n' > "$out/right" || exit 1
git add -- alpha sub/beta --cach && git commit -qm base || exit 1
base=$(git rev-parse HEAD) || exit 1
git tag v1 "$base" || exit 1
git config user.name Test || exit 1
git config user.email test@example.com || exit 1
git switch -qc topic || exit 1
printf 'topic\n' > topic || exit 1
git add topic && git commit -qm topic || exit 1
git switch -q main || exit 1
printf 'working change\n' >> alpha || exit 1
git stash push -qm fixture || exit 1
printf 'working change\n' >> alpha || exit 1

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

check_no_write() {
  label=$1; shift
  before_head=$(git rev-parse HEAD) || exit 1
  before_tree=$(git write-tree) || exit 1
  before_status=$(git status --porcelain=v1 --untracked-files=all) || exit 1
  check "$label" "$@"
  after_head=$(git rev-parse HEAD) || exit 1
  after_tree=$(git write-tree) || exit 1
  after_status=$(git status --porcelain=v1 --untracked-files=all) || exit 1
  if [ "$before_head" != "$after_head" ] || [ "$before_tree" != "$after_tree" ] || [ "$before_status" != "$after_status" ]; then
    fail=$((fail + 1))
    printf 'FAIL %s (repository state changed)\n' "$label"
  fi
}

# Unique abbreviations and their long spellings across command families.
check 'status porcelain abbreviation' status --porc
check 'status ambiguous short prefix' status --sh
check 'status short prefix n' status --n
check 'status no prefix' status --no
check 'status no-dash prefix' status --no-
check 'status no prefix with equals value' status --no-=x
check 'status short prefix with equals value' status --n=x
check 'status double negative alias with equals value' status --no-no-r=x
check 'status ambiguous prefix with attached value' status --s=x
check 'status ambiguous negative prefix' status --no-s
check 'status untracked abbreviation' status --untracked-files=no
check 'status exact option beats prefix' status --ignored=matching
check 'status ambiguous prefix with value' status --ign=matching
check 'status double negative alias' status --no-no-r
check 'status repeated negative option' status --no-renames --no-renames
check 'status negative option prefix' status -sb --no-bra
check 'status option after short option' status -s --porc
check 'status optional short value before abbreviation' status -u --porc
check 'status two unique option prefixes' status --porc --untracked-f=no
check 'status option after positional path' status alpha --porc
check 'commit dry-run only output' commit --dry --porcelain
check 'commit amend abbreviation with dry-run' commit --amen --dry-run --porcelain
check 'commit separate abbreviated message value' commit --dry-run --mess preview --porcelain
check_no_write 'commit ambiguous option leaves repository unchanged' commit --mess preview --dry --allo --porcelain
check 'branch list abbreviation' branch --lis
check 'branch shortest unique list prefix' branch --l
check 'branch negative abbreviation' branch --no-a
check 'branch rejected negative prefix' branch --no-all
check 'branch abbreviated no-value option with value' branch --l=x
check 'tag list abbreviation' tag --lis
check 'add dry-run abbreviation' add -n --all
check 'add dry-run unique ignored prefix' add -n --ver -- alpha
check 'add dry-run ambiguous ignored prefix' add -n --ign
check 'log rejected option abbreviation' log --onel -3
check 'show rejected option abbreviation' show --form=%s HEAD
check 'diff rejected option abbreviation' diff --name-on HEAD
check 'ls-files cached abbreviation' ls-files --cach
check 'ls-tree rejected option abbreviation' ls-tree --rec HEAD
check 'ls-tree format abbreviation separate' ls-tree --forma '%(objectname)' HEAD
check 'ls-tree option-looking format value' ls-tree --forma --name-o HEAD
check 'ls-tree separator consumed as format value' ls-tree --forma -- HEAD
check 'ls-tree format abbreviation attached' ls-tree --forma='%(objectname)' HEAD
check 'ls-tree format full value separate' ls-tree --format '%(objectname)' HEAD
check 'rev-parse short abbreviation' rev-parse --short HEAD
check 'stash list' stash list
check 'stash list rejected option abbreviation' stash list --max-c=1
check 'stash quiet abbreviation with pathspec' stash --qui -- sub/beta
check 'stash show stat option' stash show --stat 'stash@{0}'
check 'stash show rejected option abbreviation' stash show --inc 'stash@{0}'
check 'config list abbreviation' config --lis
check 'config legacy ambiguous get prefix' config --ge user.name
check 'config get local option abbreviation' config get --loc user.name
check 'config get ambiguous show prefix' config get --sho user.name
check 'config required file value consumes separator' -C "$out" config -f -- --ge user.name
check 'clean dry-run abbreviation' clean -n -d
check 'clean long dry-run abbreviation' clean --dry -d
check 'describe tags abbreviation' describe --ta HEAD
check 'grep extended regexp abbreviation' grep --extended-r alpha HEAD --
check 'grep ambiguous option abbreviation' grep --ext alpha HEAD --
check 'blame porcelain abbreviation' blame --porc HEAD -- alpha

# Value-taking options, both attached and separate, including option-like values.
check 'log max-count attached' log --max-count=2 HEAD
check 'log max-count separate' log --max-count 2 HEAD
check 'log format attached' log --format=%H HEAD
check 'log format separate' log --format '%H' HEAD
check 'log option-looking format value' log --format=-%H HEAD
check 'diff no-index ambiguous prefix' diff --no-index --sta /dev/null /dev/null
check 'diff no-index exact option' diff --no-index --abbrev=4 "$out/left" "$out/right"
check 'diff no-index name-only option' diff --no-index --name-only "$out/left" "$out/right"
check 'diff no-index name-only abbreviation' diff --no-index --name-on "$out/left" "$out/right"
check 'diff no-index abbreviated name-only option after path' diff --name-on --no-index "$out/left" "$out/right"
check 'diff implicit no-index abbreviated name-only option' diff --name-on "$out/left" "$out/right"
check 'diff no-index ambiguous negative option' diff --no-index --no-col "$out/left" "$out/right"
check 'branch contains separate revision' branch --contains HEAD
check 'tag list contains separate revision' tag --contains HEAD
check 'config get exact' config --get user.name
check 'grep option-looking pattern value' grep -e --alpha HEAD -- alpha
check 'grep option-looking pattern before abbreviation' grep -e --porc --extended-r HEAD -- alpha
check 'log revision then pathspec' log -1 HEAD -- alpha
check 'diff revision then pathspec' diff HEAD -- alpha
check 'ls-files pathspec after separator' ls-files -- alpha
check 'ls-files option-looking pathspec after separator' ls-files -- --cach
check 'ls-files option after positional path' ls-files alpha --cach
check 'ls-tree revision and pathspec' ls-tree HEAD -- sub/beta
check 'rev-parse show-toplevel abbreviation' rev-parse --show-t
check 'rev-parse ambiguous show prefix' rev-parse --sho

# Git's revision parser rejects abbreviated option-like revision names; preserve
# that behavior and the exact diagnostic.
check 'log rejected abbreviated revision option' log --no-such-option HEAD

printf 'option-prefixes: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
