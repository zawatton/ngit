#!/bin/sh
# checkout/switch name resolution against git: a remote branch is guessed
# only when the name resolves to nothing (a tag or commit of the same name
# wins), and switch's "a branch is expected, got ..." names the ref kind.
# Compares stdout, stderr, the exit code, HEAD and the branch list.
# Usage: sh test/switch-dwim.sh
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null
export HOME="$out" XDG_CONFIG_HOME="$out/xdg"
export GIT_AUTHOR_DATE='1700000000 +0000' GIT_COMMITTER_DATE='1700000000 +0000'
ngit="$root/bin/ngit"

# make DIR: a clone whose remote has branches foo and bar; the clone also
# has a tag foo (same name as a remote branch) and a tag v1.
make() {
  rm -rf "$out/up" "$out/$1"
  git init -q -b main "$out/up" && cd "$out/up" || exit 1
  git config user.name Test
  git config user.email test@example.com
  echo a > f && git add f && git commit -qm a
  git branch foo && git branch bar
  echo b > f && git commit -qam b
  git clone -q "$out/up" "$out/$1" && cd "$out/$1" || exit 1
  git config user.name Test
  git config user.email test@example.com
  git tag foo HEAD~1 && git tag v1 HEAD~1
}

fail=0 cases=0
check() {
  cases=$((cases + 1))
  make g; git "$@" > "$out/g.o" 2> "$out/g.e"; echo "rc=$?" >> "$out/g.o"
  g_state="$(git status -sb | head -1) $(git rev-parse HEAD) $(git branch | tr '\n' ' ')"
  make n; "$ngit" "$@" > "$out/n.o" 2> "$out/n.e"; echo "rc=$?" >> "$out/n.o"
  n_state="$(git status -sb | head -1) $(git rev-parse HEAD) $(git branch | tr '\n' ' ')"
  cd "$out" || exit 1
  if ! cmp -s "$out/g.o" "$out/n.o" || ! cmp -s "$out/g.e" "$out/n.e" \
     || [ "$g_state" != "$n_state" ]; then
    echo "FAIL $*"
    echo "git: $g_state"; cat "$out/g.o" "$out/g.e"
    echo "ngit: $n_state"; cat "$out/n.o" "$out/n.e"
    fail=1
  fi
}

check checkout foo
check checkout -q foo
check switch foo
check checkout bar
check switch bar
check checkout v1
check switch v1
check switch HEAD
check switch origin/main
check checkout origin/main
check switch main~1
check checkout nosuch
check switch nosuch
check switch --no-guess bar
check checkout --no-guess bar

if [ $fail = 0 ]; then echo "switch-dwim: $cases cases identical"; fi
exit $fail
