#!/bin/sh
# Compare Git's work-tree discovery and path interpretation with ngit when
# GIT_DIR, GIT_WORK_TREE, --git-dir, --work-tree, and core.worktree are used.
# Usage: sh test/git-dir-worktree.sh
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$HOME" "$XDG_CONFIG_HOME" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit"
repo="$out/repo"
other="$out/unrelated"
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "git-dir-worktree: $out is inside a repository; set TMPDIR elsewhere"
  exit 1
fi
mkdir -p "$other/dir" || exit 1
git init -q -b main "$repo" || exit 1
mkdir -p "$repo/sub/deep" "$repo/dir"
printf 'committed\n' > "$repo/root.txt"
printf 'nested\n' > "$repo/sub/nested.txt"
printf 'in-dir\n' > "$repo/dir/file.txt"
git -C "$repo" add -A && git -C "$repo" commit -qm initial || exit 1
printf 'changed\n' > "$repo/root.txt"
printf 'untracked\n' > "$repo/sub/new.txt"
printf 'outside\n' > "$other/dir/outside.txt"
printf 'foreign\n' > "$other/root.txt"
ulimit -v 8388608

pass=0 fail=0
mode=plain gd= wt=
run_git() {
  case $mode in
    plain) git "$@" ;;
    env-dir) GIT_DIR="$gd" git "$@" ;;
    env-dir-wt) GIT_DIR="$gd" GIT_WORK_TREE="$wt" git "$@" ;;
    cli-abs) git --git-dir="$repo/.git" --work-tree="$repo" "$@" ;;
    cli-rel) git --git-dir="$gd" --work-tree="$wt" "$@" ;;
  esac
}
run_ngit() {
  case $mode in
    plain) "$ngit" "$@" ;;
    env-dir) GIT_DIR="$gd" "$ngit" "$@" ;;
    env-dir-wt) GIT_DIR="$gd" GIT_WORK_TREE="$wt" "$ngit" "$@" ;;
    cli-abs) "$ngit" --git-dir="$repo/.git" --work-tree="$repo" "$@" ;;
    cli-rel) "$ngit" --git-dir="$gd" --work-tree="$wt" "$@" ;;
  esac
}
check() {
  label=$1; shift
  run_git "$@" > "$out/go" 2> "$out/ge"; gr=$?
  run_ngit "$@" > "$out/no" 2> "$out/ne"; nr=$?
  if [ "$gr" = "$nr" ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL $label: $* (rc $gr/$nr)"
    diff "$out/go" "$out/no" | head -8
    diff "$out/ge" "$out/ne" | head -6
  fi
}
check_set() {
  label=$1
  check "$label" rev-parse --show-toplevel
  check "$label" rev-parse --is-inside-work-tree
  check "$label" status --porcelain
  check "$label" diff
  check "$label" diff --stat HEAD
  check "$label" ls-files --stage
}

# GIT_DIR without GIT_WORK_TREE uses each invocation's current directory.
for d in "$repo" "$repo/sub" "$other"; do
  cd "$d" || exit 1
  mode=env-dir gd="$repo/.git" wt=
  check_set "GIT_DIR only cwd=$d"
done

# Absolute and relative work-tree values, with the process inside and outside
# the selected tree. Relative values are interpreted from the process cwd.
cd "$repo/sub/deep" || exit 1
mode=env-dir-wt gd="$repo/.git" wt="$repo"
check_set "absolute GIT_WORK_TREE inside"
mode=env-dir-wt gd=../../.git wt=../..
check_set "relative GIT_DIR and GIT_WORK_TREE inside"
cd "$other" || exit 1
mode=env-dir-wt gd="$repo/.git" wt="$repo"
check_set "absolute GIT_WORK_TREE outside"
check "absolute GIT_WORK_TREE outside path root" diff -- root.txt
check "absolute GIT_WORK_TREE outside path root" ls-files -- root.txt
mode=env-dir-wt gd=../repo/.git wt=../repo
check_set "relative GIT_DIR and GIT_WORK_TREE outside"

# Command-line overrides, both absolute and cwd-relative.
cd "$repo/sub" || exit 1
mode=cli-abs gd= wt=
check_set "absolute --git-dir/--work-tree"
mode=cli-rel gd=../.git wt=..
check_set "relative --git-dir/--work-tree"

# core.worktree is relative to the git directory, for both explicit GIT_DIR
# and discovery from the repository's .git directory.
git -C "$repo" config core.worktree "$other" || exit 1
cd "$repo/sub" || exit 1
mode=plain
check_set "discovered absolute core.worktree selects alternate tree"
mode=env-dir gd="$repo/.git" wt=
check_set "explicit GIT_DIR absolute core.worktree selects alternate tree"
git -C "$repo" config --unset core.worktree || exit 1
git -C "$repo" config core.worktree ../../unrelated || exit 1
cd "$repo/sub" || exit 1
mode=plain
check_set "discovered relative core.worktree selects alternate tree"
mode=env-dir gd="$repo/.git" wt=
check_set "explicit GIT_DIR relative core.worktree selects alternate tree"
git -C "$repo" config --unset core.worktree || exit 1

# core.bare suppresses implicit work-tree discovery for GIT_DIR-only calls.
git -C "$repo" config core.bare true || exit 1
cd "$other" || exit 1
mode=env-dir gd="$repo/.git" wt=
check_set "core.bare with GIT_DIR"
git -C "$repo" config --unset core.bare || exit 1

# Explicit work tree takes precedence over core.worktree, and discovery honors
# an exported GIT_WORK_TREE even when the repository is found from a subdir.
git -C "$repo" config core.worktree "$other" || exit 1
cd "$repo/sub" || exit 1
mode=env-dir-wt gd="$repo/.git" wt="$repo"
check_set "GIT_WORK_TREE overrides core.worktree"
mode=plain
GIT_WORK_TREE="$repo" check "discovered GIT_WORK_TREE" rev-parse --show-toplevel
GIT_WORK_TREE="$repo" check "discovered GIT_WORK_TREE" rev-parse --is-inside-work-tree
GIT_WORK_TREE="$repo" check "discovered GIT_WORK_TREE" status --porcelain
GIT_WORK_TREE="$repo" check "discovered GIT_WORK_TREE" diff
GIT_WORK_TREE="$repo" check "discovered GIT_WORK_TREE" diff --stat HEAD
GIT_WORK_TREE="$repo" check "discovered GIT_WORK_TREE" ls-files --stage

# A bare repository stays outside a work tree; the same repository addressed
# through GIT_DIR remains work-tree aware when GIT_WORK_TREE is supplied.
git clone -q --bare "$repo" "$out/bare.git" || exit 1
cd "$other" || exit 1
mode=env-dir gd="$out/bare.git" wt=
check_set "bare GIT_DIR"
mode=env-dir-wt gd="$out/bare.git" wt="$repo"
check_set "bare GIT_DIR with GIT_WORK_TREE"
git -C "$out/bare.git" config core.bare true || exit 1
cd "$out/bare.git" || exit 1
mode=plain
check_set "bare repository"

# GIT_IMPLICIT_WORK_TREE=false leaves GIT_DIR alone without a work tree.
cd "$other" || exit 1
mode=env-dir gd="$repo/.git" wt=
GIT_IMPLICIT_WORK_TREE=false check "implicit off" rev-parse --is-inside-work-tree
GIT_IMPLICIT_WORK_TREE=false check "implicit off" diff --stat HEAD~0 HEAD
GIT_IMPLICIT_WORK_TREE=false check "implicit off" status --porcelain

# A linked worktree: discovered through its .git file, named by GIT_DIR as
# that gitfile, and with extensions.worktreeConfig and core.worktree in
# config.worktree.
git -C "$repo" worktree add -q "$out/linked" -b linked || exit 1
printf 'linked change\n' > "$out/linked/root.txt"
cd "$out/linked/sub" || exit 1
mode=plain
check_set "linked worktree"
cd "$other" || exit 1
mode=env-dir gd="$out/linked/.git" wt=
check_set "GIT_DIR names a gitfile"
git -C "$repo" config extensions.worktreeConfig true || exit 1
git -C "$out/linked" config --worktree core.worktree "$out/linked" || exit 1
cd "$other" || exit 1
mode=env-dir gd="$repo/.git/worktrees/linked" wt=
check_set "worktree config core.worktree"
git -C "$repo" config --unset extensions.worktreeConfig || exit 1

# Errors in discovery are not "outside a repository": a bad config line or
# an empty GIT_WORK_TREE still dies.
cd "$repo" || exit 1
mode=plain
cp .git/config "$out/config.saved" && printf '[core\n' >> .git/config || exit 1
check "bad config" diff
check "bad config" config -l
check "bad config" status --porcelain
cp "$out/config.saved" .git/config || exit 1
GIT_WORK_TREE= check "empty GIT_WORK_TREE" diff
GIT_WORK_TREE= check "empty GIT_WORK_TREE" status --porcelain

echo "git-dir-worktree: $pass passed, $fail failed"
[ "$fail" -eq 0 ]
