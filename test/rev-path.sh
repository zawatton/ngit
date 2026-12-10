#!/bin/sh
# rev-parse must read arguments in order as builtin/rev-parse.c does.
# - Options act where they appear (--verify, --short, -q, --abbrev-ref).
# - "^X" is X excluded; an empty name ("^", "~1", "^{tree}") is no
#   revision.
# - The first argument that is no revision starts the paths: it and every
#   later argument are printed and must exist (verify_filename), relative
#   to the invocation directory; ".." alone, "." and wildcards are paths.
#   An option after a path must come before it.  A missing path is
#   "ambiguous argument" first and "no such path" later; an unknown
#   TREE in TREE:PATH is "invalid object name".
# - --verify and --short print no paths, "--" or --end-of-options.
# - After "--" (even after --end-of-options) arguments are printed as they are, and an unknown name
#   before it is a bad revision.
# Usage: sh test/rev-path.sh
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null
export HOME="$out" XDG_CONFIG_HOME="$out/xdg"
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit"
git init -q -b main "$out/r" && cd "$out/r" || exit 1
echo a > f && git add f && git commit -qm root || exit 1
git branch side
echo b >> f && mkdir -p sub/deep && echo x > sub/x && echo y > sub/deep/y
git add . && git commit -qm two || exit 1
ln -s nowhere dangle
fail=0 pass=0
check() {
  git "$@" > "$out/go" 2> "$out/ge"; gr=$?
  "$ngit" "$@" > "$out/no" 2> "$out/ne"; nr=$?
  if [ $gr = $nr ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL ($(pwd | sed "s|^$out/r|.|")) $* (rc $gr/$nr)"
    diff "$out/go" "$out/no" | head -4; diff "$out/ge" "$out/ne" | head -4
  fi
}
ulimit -v 8388608
for d in . sub sub/deep; do
  cd "$out/r/$d" || exit 1
  # Paths, as the first non-revision and after it.
  for a in .. . ./ ../ ... f sub sub/ sub/x f/ f/.. nosuch/.. sub/.. dangle \
           '' nosuch 'f*' 'no\*' 'no\\x' ':(glob)x' :/ :/f :/nosuch :/sub/x \
           ':!nosuch' ':!' ':^' deep/y x; do
    check rev-parse "$a"
    check rev-parse HEAD "$a"
    check rev-parse "$a" HEAD
    check rev-parse "$a" nosuch
    check rev-parse "$a" ..
  done
  check rev-parse --verify ..
  check rev-parse -q --verify ..
  check rev-parse --abbrev-ref ..
  check rev-parse --short .. HEAD
  # Options after a path.
  check rev-parse .. --short
  check rev-parse .. --verify
  check rev-parse .. --show-toplevel
  check rev-parse .. -q
  # "--" and --end-of-options.
  check rev-parse HEAD -- ..
  check rev-parse .. -- HEAD
  check rev-parse nosuch -- HEAD
  check rev-parse -- ..
  check rev-parse -- -x nosuch --verify
  check rev-parse .. -- x
  check rev-parse --verify HEAD -- x
  check rev-parse --verify nosuch -- x
  check rev-parse --end-of-options HEAD
  check rev-parse --end-of-options -x
  check rev-parse --end-of-options --verify
  check rev-parse --end-of-options -- HEAD
  check rev-parse --show-toplevel -- x
  check rev-parse -- --show-toplevel
done
cd "$out/r" || exit 1
# Excluded and empty names.
for a in '^' '^^' '^..' ^HEAD ^HEAD~1 ^main ^nosuch ^f '^HEAD@{1}' \
         '~1' '~' '^{tree}' '^0' '' @ '@^' '@~1'; do
  check rev-parse "$a"
  check rev-parse --verify "$a"
  check rev-parse --verify -q "$a"
  check rev-parse --abbrev-ref "$a"
  check cat-file -t "$a"
done
check rev-parse ^HEAD~1 HEAD
check rev-parse --short ^HEAD
check rev-parse --abbrev-ref ^side main
check rev-parse --abbrev-ref HEAD~1..main
# TREE:PATH diagnostics.
for a in nosuch:x HEAD~9:x ^nosuch:x ^HEAD:f ^HEAD:nosuch HEAD:nosuch f:x ^f:x \
         HEAD~9 'HEAD@{2023-11-17 12:00}:x' sub/x:y; do
  check rev-parse "$a"
  check rev-parse --verify "$a"
done
# Options act where they appear.
check rev-parse HEAD --verify
check rev-parse HEAD --short
check rev-parse HEAD --short HEAD
check rev-parse --verify HEAD --abbrev-ref
check rev-parse HEAD --abbrev-ref HEAD
check rev-parse --verify HEAD --short=7
check rev-parse --verify nosuch -q
check rev-parse --verify -q nosuch
# --verify and --short print no paths, "--" or --end-of-options.
check rev-parse --verify --end-of-options HEAD
check rev-parse --short HEAD -- x
check rev-parse HEAD -- x --verify
check rev-parse --abbrev-ref @~0
check rev-parse --abbrev-ref ^@
echo "rev-path: $pass passed, $fail failed"
[ $fail = 0 ]
