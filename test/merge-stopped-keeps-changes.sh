#!/bin/sh
# A merge that stops because of local changes leaves index, HEAD and every file
# of the work tree as they were, and says the same as git.
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
ngit=${NGIT:-$root/bin/ngit}
tmp=$(mktemp -d); trap 'rm -rf "$tmp"' EXIT
export HOME="$tmp" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1 LC_ALL=C.UTF-8
export GIT_AUTHOR_NAME=A GIT_AUTHOR_EMAIL=a@e GIT_COMMITTER_NAME=A GIT_COMMITTER_EMAIL=a@e
fixture=$tmp/fixture; mkdir -p "$fixture/d"; cd "$fixture"
git init -q -b main
for f in a b d/é x; do echo one > "$f"; done
git add -A; git commit -qm one
git checkout -q -b side; echo side > b; git commit -qam side
git checkout -q main; echo two > x; git commit -qam two
passed=0 failed=0
state() {
  (cd "$1" && git ls-files -s && git rev-parse HEAD && find . -path ./.git -prune -o ! -type d -print |
     LC_ALL=C sort | while read -r f; do stat -c '%A %n' "$f"; cksum < "$f"; done)
}
# check LABEL SETUP
check() {
  for side in git ngit; do
    rm -rf "$tmp/$side"; cp -a "$fixture" "$tmp/$side"
    (cd "$tmp/$side" && eval "$2") > /dev/null
    state "$tmp/$side" > "$tmp/$side.before"
    prog=git; [ $side = git ] || prog=$ngit
    rc=0; (cd "$tmp/$side" && "$prog" merge --no-edit side) > "$tmp/$side.out" 2> "$tmp/$side.err" || rc=$?
    echo "$rc" >> "$tmp/$side.out"; state "$tmp/$side" > "$tmp/$side.after"
  done
  if [ "$rc" != 0 ] && cmp -s "$tmp/git.out" "$tmp/ngit.out" && cmp -s "$tmp/git.err" "$tmp/ngit.err" &&
     cmp -s "$tmp/ngit.before" "$tmp/ngit.after" && cmp -s "$tmp/git.after" "$tmp/ngit.after"; then
    passed=$((passed + 1))
  else
    failed=$((failed + 1)); echo "FAIL $1"
    diff "$tmp/git.err" "$tmp/ngit.err" || :
    diff "$tmp/ngit.before" "$tmp/ngit.after" || :
  fi
}
check 'removed from the index only' 'git rm -q --cached a'
check 'removed from the index, edited' 'git rm -q --cached a; echo mine > a'
check 'removed from the index, executable' 'git rm -q --cached a; chmod +x a'
check 'staged' 'echo mine > a; git add a'
check 'staged, then edited' 'echo mine > a; git add a; echo more > a'
check 'staged, then deleted' 'echo mine > a; git add a; rm a'
check 'staged and another edited' 'echo mine > a; git add a; echo more > x'
check 'staged non-ASCII name' 'echo mine > d/é; git add -A'
check 'staged new file' 'echo mine > new; git add new'
check 'staged new file, then edited' 'echo mine > new; git add new; echo more > new'
check 'staged deletion' 'git rm -q a'
check 'staged link' 'ln -sf b a; git add a'
check 'edited file the merge changes' 'echo mine > b'
check 'edited file the merge changes, another too' 'echo mine > b; echo more > a'
check 'untracked and staged' 'echo mine > u; echo mine > a; git add a'
echo "merge-stopped-keeps-changes: $passed passed, $failed failed"
[ "$failed" = 0 ]
