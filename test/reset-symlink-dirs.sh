#!/bin/sh
# Index refresh with leading directories replaced by symbolic links: the
# files below them count as deleted (has_symlink_leading_path), at every
# depth and next to clean sibling directories.  Compares reset's output
# and the index with git.
# Usage: sh test/reset-symlink-dirs.sh
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null
export HOME="$out" XDG_CONFIG_HOME="$out/xdg"
export GIT_AUTHOR_DATE='1700000000 +0000' GIT_COMMITTER_DATE='1700000000 +0000'
ngit="$root/bin/ngit"

# make DIR MUTATION: commit a tree of nested directories, wait out the
# racy-timestamp window, then apply MUTATION (with $o the link target area).
make() {
  o="$out/other-$1"
  mkdir -p "$o/q"
  git init -q "$out/$1" && cd "$out/$1" || exit 1
  git config user.name Test
  git config user.email test@example.com
  mkdir -p a/b/c a/bb d/e/f d/e2 x
  for p in a/b/c/1 a/b/c/2 a/b/3 a/bb/4 a/5 d/e/f/6 d/e/7 d/e2/8 d/9 x/10 top; do
    echo "$p" > "$p"
  done
  git add -A && git commit -qm init || exit 1
  sleep 1.1
  eval "$2"
}

m1='cp -r a/b "$o/b"; rm -rf a/b; ln -s "$o/b" a/b; cp -r d/e/f "$o/f"; rm -rf d/e/f; ln -s "$o/f" d/e/f; rm -rf x; ln -s "$o/q" x; echo x/10 > "$o/q/10"'
m2='cp -r a "$o/a"; rm -rf a; ln -s "$o/a" a'
m3='cp -r d/e "$o/e"; rm -rf d/e; ln -s "$o/e" d/e; echo changed >> d/e2/8'
m4='echo changed >> a/bb/4'

fail=0 cases=0
for m in "$m1" "$m2" "$m3" "$m4"; do
  for args in "reset" "reset HEAD -- a d"; do
    cases=$((cases + 1))
    rm -rf "$out/g" "$out/n" "$out/other-g" "$out/other-n"
    make g "$m"; git $args > "$out/g.out" 2>&1; echo "rc=$?" >> "$out/g.out"
    g_index=$(git ls-files -s)
    make n "$m"; "$ngit" $args > "$out/n.out" 2>&1; echo "rc=$?" >> "$out/n.out"
    n_index=$(git ls-files -s)
    cd "$out" || exit 1
    if ! cmp -s "$out/g.out" "$out/n.out" || [ "$g_index" != "$n_index" ]; then
      echo "FAIL $args with: $m"
      echo "git:"; cat "$out/g.out"; echo "ngit:"; cat "$out/n.out"
      fail=1
    fi
  done
done

if [ $fail = 0 ]; then echo "reset-symlink-dirs: $cases cases identical"; fi
exit $fail
