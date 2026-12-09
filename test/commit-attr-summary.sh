#!/bin/sh
# Commit summaries when .gitattributes exists only in the index: the
# binary attribute must come from the index that commit has just written
# (the staged, -a, partial, changed and removed attribute file cases).
# Compares output, HEAD and the index with git.
# Usage: sh test/commit-attr-summary.sh
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null
export HOME="$out" XDG_CONFIG_HOME="$out/xdg"
export GIT_AUTHOR_DATE='1700000000 +0000' GIT_COMMITTER_DATE='1700000000 +0000'
ngit="$root/bin/ngit"

# make DIR: a repository whose .gitattributes is committed, then deleted
# from the work tree, so attribute lookups fall back to the index.
make() {
  git init -q "$out/$1" && cd "$out/$1" || exit 1
  git config user.name Test
  git config user.email test@example.com
  printf '*.dat binary\n' > .gitattributes
  printf 'a\n' > x.dat; printf 'a\n' > y.txt
  mkdir sub; printf 'q\n' > sub/z.dat
  git add -A && git commit -qm init || exit 1
  rm .gitattributes
}

fail=0 cases=0
# check NAME SETUP ARGS...: run SETUP then commit ARGS with git and ngit.
check() {
  name=$1 setup=$2; shift 2
  cases=$((cases + 1))
  rm -rf "$out/g" "$out/n"
  make g; eval "$setup"; git "$@" > "$out/g.out" 2>&1
  g_head=$(git rev-parse HEAD); g_index=$(git ls-files -s)
  make n; eval "$setup"; "$ngit" "$@" > "$out/n.out" 2>&1
  n_head=$(git rev-parse HEAD); n_index=$(git ls-files -s)
  cd "$out" || exit 1
  if ! cmp -s "$out/g.out" "$out/n.out" || [ "$g_head" != "$n_head" ] \
     || [ "$g_index" != "$n_index" ]; then
    echo "FAIL $name"
    echo "git:"; cat "$out/g.out"; echo "ngit:"; cat "$out/n.out"
    fail=1
  fi
}

check "staged" 'printf "b\nc\n" > x.dat; printf "b\n" >> y.txt; printf "r\n" >> sub/z.dat; git add x.dat y.txt sub/z.dat' commit -m m
check "all" 'printf "b\nc\n" > x.dat; printf "b\n" >> y.txt' commit -a -m m
check "partial" 'printf "b\nc\n" > x.dat; printf "b\n" >> y.txt' commit -m m x.dat y.txt
check "changed" 'printf "*.txt binary\n" > .gitattributes; printf "b\n" >> y.txt; printf "b\n" >> x.dat; git add y.txt x.dat .gitattributes; rm .gitattributes' commit -m m
check "removed" 'printf "b\n" >> y.txt; printf "b\n" >> x.dat; git add y.txt x.dat; git rm -q --cached .gitattributes' commit -m m

if [ $fail = 0 ]; then echo "commit-attr-summary: $cases cases identical"; fi
exit $fail
