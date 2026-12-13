#!/bin/sh
# Compare repository path queries with Git, including worktree common paths.
# Git 2.47.3 echoes --git-path=<path> as an unknown flag; ngit must too.
# NGIT_TEST_BIN and NGIT_TEST_SKIP_BUILD allow testing an archived baseline.
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
: "${TMPDIR:?Set TMPDIR to a writable directory outside any repository}"
if [ "${NGIT_TEST_SKIP_BUILD:-0}" != 1 ]; then
  sh "$root/tools/build-elc.sh" >/dev/null || exit 1
fi
out=$(mktemp -d "$TMPDIR/rev-parse-paths.XXXXXXXX") || exit 1
trap 'rm -rf "$out"' EXIT HUP INT TERM
unset GIT_DIR GIT_WORK_TREE GIT_COMMON_DIR GIT_INDEX_FILE GIT_OBJECT_DIRECTORY GIT_ALTERNATE_OBJECT_DIRECTORIES
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null
export XDG_CONFIG_HOME="$out/xdg"
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE='1700000000 +0000' GIT_COMMITTER_DATE='1700000000 +0000'
ngit=${NGIT_TEST_BIN:-$root/bin/ngit}
repo=$out/repo
mkdir -p "$out/other" "$XDG_CONFIG_HOME"
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1; then
  echo 'rev-parse-paths: TMPDIR is inside a repository' >&2
  exit 1
fi
git init -q -b main "$repo" || exit 1
mkdir -p "$repo/sub/deep"
printf 'fixture\n' > "$repo/file"
git -C "$repo" add file && git -C "$repo" commit -qm fixture || exit 1
git -C "$repo" update-index --split-index || exit 1
git -C "$repo" worktree add -qb linked "$out/linked" || exit 1
mkdir -p "$out/linked/sub/deep"
git clone -q --bare "$repo" "$out/bare.git" || exit 1
git init -q -b main --separate-git-dir="$out/separate.git" "$out/gitfile" || exit 1
printf 'gitfile fixture\n' > "$out/gitfile/file"
git -C "$out/gitfile" add file && git -C "$out/gitfile" commit -qm fixture || exit 1
ln -s "$repo" "$out/symlink" || exit 1
ulimit -v 8388608
pass=0 fail=0
mode=plain gd= wt=
run() {
  program=$1; shift
  case $mode in
    plain) "$program" "$@" ;;
    env) GIT_DIR="$gd" "$program" "$@" ;;
    env-wt) GIT_DIR="$gd" GIT_WORK_TREE="$wt" "$program" "$@" ;;
    cli) "$program" --git-dir="$gd" --work-tree="$wt" "$@" ;;
    bare) "$program" --bare "$@" ;;
    change) "$program" -C "$repo" -C sub -C deep "$@" ;;
  esac
}
compare() {
  name=$1; shift
  run git "$@" > "$out/go" 2> "$out/ge"; gr=$?
  run "$ngit" "$@" > "$out/no" 2> "$out/ne"; nr=$?
  verdict "$name" "$gr" "$nr"
}
verdict() {
  if [ "$2" = "$3" ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1))
    echo "FAIL $label / $1 (rc $2/$3)"
    diff -u "$out/go" "$out/no" | head -12
    diff -u "$out/ge" "$out/ne" | head -12
  fi
}
equals() {
  run git rev-parse "--git-path=$1" > "$out/go" 2> "$out/ge"; gr=$?
  run "$ngit" rev-parse "--git-path=$1" > "$out/no" 2> "$out/ne"; nr=$?
  verdict "equals spelling $1" "$gr" "$nr"
}
queries() {
  compare 'repository paths and prefix' rev-parse --git-dir --absolute-git-dir --git-common-dir --show-prefix --show-cdup --shared-index-path
  compare 'repository booleans' rev-parse --is-inside-work-tree --is-inside-git-dir --is-bare-repository
  compare '--show-toplevel' rev-parse --show-toplevel
  for path in objects hooks info/exclude; do
    compare "--git-path $path" rev-parse --git-path "$path"
  done
  equals objects
  compare 'mixed revisions' rev-parse --git-dir HEAD --show-prefix --git-path objects HEAD --git-common-dir
  # Symbolic and quoting options take a separate code path; path queries must still work there.
  compare 'mixed with symbolic names' rev-parse --symbolic-full-name HEAD --show-prefix --git-path objects --abbrev-ref HEAD --git-dir
  compare 'mixed with --sq and --all' rev-parse --sq --show-cdup --all --git-common-dir
}
for setup in root sub deep dotgit objects linked linked-sub bare bare-flag bare-root env-absolute env-relative env-worktree cli-absolute cli-relative change gitfile symlink gitfile-env linked-env; do
  mode=plain gd= wt=
  case $setup in
    root) cwd=$repo ;;
    sub) cwd=$repo/sub ;;
    deep) cwd=$repo/sub/deep ;;
    dotgit) cwd=$repo/.git ;;
    objects) cwd=$repo/.git/objects ;;
    linked) cwd=$out/linked ;;
    linked-sub) cwd=$out/linked/sub ;;
    bare) cwd=$out/bare.git ;;
    bare-flag) cwd=$repo/.git; mode=bare ;;
    bare-root) cwd=$repo; mode=bare ;;
    env-absolute) cwd=$repo/sub; mode=env; gd=$repo/.git ;;
    env-relative) cwd=$repo/sub/deep; mode=env; gd=../../.git ;;
    env-worktree) cwd=$out/other; mode=env-wt; gd=$repo/.git; wt=$repo ;;
    cli-absolute) cwd=$out/other; mode=cli; gd=$repo/.git; wt=$repo ;;
    cli-relative) cwd=$repo/sub/deep; mode=cli; gd=../../.git; wt=../.. ;;
    change) cwd=$out/other; mode=change ;;
    gitfile) cwd=$out/gitfile ;;
    symlink) cwd=$out/symlink/sub ;;
    gitfile-env) cwd=$out/other; mode=env; gd=$out/gitfile/.git ;;
    linked-env) cwd=$out/linked/sub; mode=env; gd=$out/linked/.git ;;
  esac
  cd "$cwd" || exit 1
  label=$setup
  queries
done
# More spellings and per-worktree/common-dir exceptions at both roots.
for setup in root linked; do
  label=$setup-extra
  mode=plain
  if [ "$setup" = root ]; then cd "$repo"; else cd "$out/linked"; fi
  for path in HEAD info/grafts refs/heads/main index logs/HEAD config config.worktree; do
    compare "--git-path $path" rev-parse --git-path "$path"
    equals "$path"
  done
  compare 'missing git-path argument' rev-parse --git-path
  for hooks in custom-hooks "$out/absolute-hooks"; do
    git config core.hooksPath "$hooks" || exit 1
    compare "core.hooksPath $hooks" rev-parse --git-path hooks
    equals hooks
  done
  git config --unset core.hooksPath || exit 1
  mkdir -p "$out/alternate-objects"
  GIT_OBJECT_DIRECTORY="$out/alternate-objects" compare 'GIT_OBJECT_DIRECTORY' rev-parse --git-path objects
  GIT_OBJECT_DIRECTORY="$out/alternate-objects" equals objects
  GIT_INDEX_FILE="$out/custom-index" compare 'GIT_INDEX_FILE' rev-parse --git-path index
  GIT_INDEX_FILE="$out/custom-index" equals index
done
label=normal-index
cd "$repo" || exit 1
git update-index --no-split-index || exit 1
compare 'no shared index' rev-parse --shared-index-path
compare 'consecutive git-path arguments and revisions' rev-parse HEAD --git-path hooks --git-path -option-like --git-path objects HEAD

echo "rev-parse-paths: $pass passed, $fail failed"
[ "$fail" -eq 0 ]
