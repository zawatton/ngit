#!/bin/sh
# Compare what a rejected `worktree add' leaves behind with git: the tree may
# be new, empty, reached through a symbolic link, occupied, or nested.
set -eu
ulimit -v 8388608
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
tmp=$(mktemp -d "${TMPDIR:-/tmp}/ngit-worktree-failure.XXXXXXXX")
trap 'rm -rf "$tmp"' EXIT
export HOME="$tmp" GIT_CONFIG_NOSYSTEM=1 LC_ALL=C
export GIT_AUTHOR_NAME=a GIT_AUTHOR_EMAIL=a@example.com GIT_AUTHOR_DATE='1700000000 +0000'
export GIT_COMMITTER_NAME=a GIT_COMMITTER_EMAIL=a@example.com GIT_COMMITTER_DATE='1700000000 +0000'

run_case() { # PROGRAM HOOK KIND
  dir=$tmp/case
  rm -rf "$dir"; mkdir -p "$dir/m"; git init -q "$dir/m"; cd "$dir/m"
  mkdir s; echo x >s/f; echo y >g; git add .; git commit -qm i
  target=../w
  case $3 in
    empty) mkdir ../w ;;
    symlink) mkdir ../t; ln -s t ../w ;;
    occupied) mkdir ../w; echo k >../w/k ;;
    nested) target=../p/q/w ;;
  esac
  name=reference-transaction
  case $2 in
    head) body='[ "$1" = prepared ] && grep -q " HEAD$" && exit 1; exit 0' ;;
    orig-head) body='[ "$1" = prepared ] && grep -q ORIG_HEAD && exit 1; exit 0' ;;
    checkout) name=post-checkout; body='exit 3' ;;
  esac
  printf '#!/bin/sh\n%s\n' "$body" >".git/hooks/$name"; chmod +x ".git/hooks/$name"
  status=0
  "$1" worktree add --detach "$target" HEAD >"$tmp/output" 2>&1 </dev/null || status=$?
  echo "status $status"; cat "$tmp/output"
  cd "$dir"
  find . -path ./m/.git/objects -prune -o -path ./m/.git/hooks -prune -o -print | sort |
    grep -v 'm/.git/\(info\|description\|branches\)'
}

passed=0; failed=0
for hook in head orig-head checkout; do
  for kind in absent empty symlink occupied nested; do
    (run_case git "$hook" "$kind") >"$tmp/expected" 2>&1
    (run_case "$root/bin/ngit" "$hook" "$kind") >"$tmp/actual" 2>&1
    if cmp -s "$tmp/expected" "$tmp/actual"; then passed=$((passed + 1))
    else failed=$((failed + 1)); echo "FAIL $hook $kind"; diff "$tmp/expected" "$tmp/actual" || :; fi
  done
done
echo "worktree-add-failure: $passed passed, $failed failed"
[ "$passed" -gt 0 ] && [ "$failed" -eq 0 ]
