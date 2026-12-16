#!/bin/sh
# --all takes the HEADs of the other worktrees (revision.c, refs.c
# other_head_refs) unless --single-worktree comes first.  Compare log and
# rev-list with git from the main worktree, linked worktrees and a bare
# repository.
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d) || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$HOME" "$XDG_CONFIG_HOME" || exit 1
git config --global init.defaultBranch main || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
ngit="$root/bin/ngit"
n=0
commit() {
  n=$((n + 1))
  GIT_AUTHOR_DATE="@$((1700000000 + n * 60)) +0000" \
  GIT_COMMITTER_DATE="@$((1700000000 + n * 60)) +0000" \
    git -C "$1" commit --allow-empty -qm "$2" || exit 1
}
r="$out/repo"
git init -q -b main "$r" || exit 1
commit "$r" A; commit "$r" B
git -C "$r" branch feat || exit 1
commit "$r" C
# wt1: detached, with commits no ref reaches.
git -C "$r" worktree add -q --detach "$out/wt1" HEAD~1 || exit 1
commit "$out/wt1" D1; commit "$out/wt1" D2
# wt2: on a branch (reachable from refs anyway), one commit ahead.
git -C "$r" worktree add -q "$out/wt2" feat || exit 1
commit "$out/wt2" F
# wt3: unborn branch; its HEAD does not resolve and is skipped.
git -C "$r" worktree add -q --orphan -b orphan "$out/wt3" || exit 1
# wt4: detached at its own commit, then its gitdir file goes missing, so
# get_linked_worktree skips it.
git -C "$r" worktree add -q --detach "$out/wt4" main || exit 1
commit "$out/wt4" G
mv "$r/.git/worktrees/wt4/gitdir" "$out/wt4-gitdir.saved" || exit 1
# The main worktree itself is detached at a commit only it reaches.
git -C "$r" checkout -q --detach main || exit 1
commit "$r" M
# wt5: detached on a commit that is also only in a linked worktree; run
# from it so the main worktree's HEAD counts as "other".
git -C "$r" worktree add -q --detach "$out/wt5" main~1 || exit 1
commit "$out/wt5" W
# A bare repository with a detached linked worktree.
b="$out/bare.git"
git clone -q --bare "$r" "$b" || exit 1
git -C "$b" worktree add -q --detach "$out/bwt" main || exit 1
commit "$out/bwt" BW

pass=0 fail=0 cases=0
check() {
  dir=$1; shift
  (cd "$dir" && git "$@") >"$out/g" 2>"$out/ge"; grc=$?
  (cd "$dir" && "$ngit" "$@") >"$out/n" 2>"$out/ne"; nrc=$?
  cases=$((cases + 1))
  if [ "$grc" = "$nrc" ] && cmp -s "$out/g" "$out/n"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1))
    printf 'FAIL %s: %s (git %s, ngit %s)\n' "$dir" "$*" "$grc" "$nrc"
  fi
}
for dir in "$r" "$out/wt1" "$out/wt2" "$out/wt3" "$out/wt5" "$b" "$out/bwt"; do
  check "$dir" rev-list --all
  check "$dir" rev-list --count --all
  check "$dir" rev-list --single-worktree --all
  check "$dir" rev-list --count --single-worktree --all
  check "$dir" rev-list --all --single-worktree
  check "$dir" rev-list --topo-order --all
  check "$dir" rev-list --date-order --parents --all
  check "$dir" rev-list --reverse --all
  check "$dir" rev-list --all --not main
  check "$dir" rev-list --count main --not --all
  check "$dir" rev-list --boundary --all ^main
  check "$dir" rev-list --objects --all
  check "$dir" log --format=%H%x20%s --all
  check "$dir" log --oneline --single-worktree --all
  check "$dir" log --oneline --graph --all
  check "$dir" log --format=%s --all --max-count=3
  check "$dir" log --format=%s --all --author=Test --since=@1700000000
  check "$dir" log --format=%s --not --all
done
printf 'log-all-worktrees: %d cases, %d passed, %d failed\n' "$cases" "$pass" "$fail"
[ "$cases" -ge 120 ] && [ "$fail" -eq 0 ]
