#!/bin/sh
# stash push -u/-a with pathspecs: Git saves the stash, then adds the pathspecs
# in a child command before it removes anything.  A pathspec without a match or
# an ignored path fails there, which keeps the stash and the changes.
# Each case runs in a fresh copy of one repository for git and ngit; output,
# exit status, index, work tree and stash objects must be equal.
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
ngit=${NGIT:-$root/bin/ngit}
out=$(mktemp -d "$TMPDIR/stash-untracked.XXXXXX") || exit 2
trap 'rm -rf "$out"' 0
export GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/config" LC_ALL=C
export GIT_AUTHOR_DATE='1700000000 +0000' GIT_COMMITTER_DATE='1700000000 +0000'
printf '[user]\n\tname = t\n\temail = t@example.com\n' > "$out/config"
pass=0 fail=0 n=0

(mkdir "$out/base" && cd "$out/base" && git init -q . && mkdir d empty &&
 for f in a.c b.c s.c d/x.c gone.c; do echo 1 > "$f"; done && echo '*.ig' > .gitignore &&
 git add . && git commit -qm one && for f in a.c b.c s.c d/x.c; do echo 2 > "$f"; done &&
 git add s.c && echo 3 >> s.c && rm gone.c && echo n > new.c && git add new.c &&
 for f in u.c d/u.c q.ig d/q.ig 'a b'; do echo u > "$f"; done && ln -s d lnk &&
 git init -q nested && git -C nested commit -q --allow-empty -m n) || exit 2
cp -a "$out/base" "$out/unborn" && git init -q "$out/unborn/unborn" || exit 2

base=base
same() { # COMMAND...
  n=$((n + 1))
  for s in g n; do
    [ $s = g ] && bin=git || bin=$ngit
    cp -a "$out/$base" "$out/w"
    (cd "$out/w" && "$bin" "$@" < /dev/null; echo "rc $?") > "$out/$s.o" 2>&1
    (cd "$out/w" && git status --porcelain -uall --ignored; git ls-files -s; git stash list
     git rev-parse -q --verify 'stash^{tree}' 'stash^2^{tree}' 'stash^3^{tree}'
     find . -path ./.git -prune -o -path './*nested/.git' -prune -o -type f -print |
       sort | while IFS= read -r f; do echo "$f"; cat "$f"; done) > "$out/$s.s" 2>&1
    mv "$out/w" "$out/w$n$s"
  done
  if cmp -s "$out/g.o" "$out/n.o" && cmp -s "$out/g.s" "$out/n.s"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL in $base: $*"
    diff "$out/g.o" "$out/n.o"; diff "$out/g.s" "$out/n.s"
  fi
}

# A miss anywhere in the list, with -u and with -a.
for o in -u -a; do
  same stash push $o a.c nosuch
  same stash push $o nosuch a.c
  same stash push $o nosuch
  same stash push $o nosuch1 nosuch2 u.c
  same stash push $o '*.c' 'zz*'
  same stash push $o '*.zz'
  same stash push $o u.c q.ig
  same stash push $o q.ig
  same stash push $o d nosuch
  same stash push $o d u.c
  same stash push $o empty a.c
  same stash push $o gone.c new.c
  same stash push $o nested a.c
  same stash push $o nested nosuch
  same stash push $o .
done
same stash push -q -u a.c nosuch
same stash push -u -m msg a.c nosuch
same stash -u -- a.c nosuch
same stash push -u 'a b' nosuch
same stash push -u 'no such' a.c
same stash push -u d/nodir/x a.c
same stash push -u d/nosuch d/x.c
same stash push -u a.c/x a.c
same stash push -u lnk/x a.c
same stash push -u lnk a.c
same stash push -u
same stash push a.c nosuch
same stash push a.c u.c

# --keep-index checks the saved index out, which lacks untracked paths.
same stash push -k -u a.c nosuch
same stash push -k -u a.c s.c
same stash push -k -u u.c
same stash push -k -u u.c s.c
same stash push -k -u d
same stash push -k -u 'u*' s.c
same stash push -k -a q.ig s.c
same stash push -k -u nested a.c
same stash push -k -u a.c ':!u.c'
same stash push -k -u

# The message shows the pathspec as Git hands it to the child.
for p in ':(icase)NOSUCH' ':(top)nosuch' ':/nosuch' ':(literal)n*' ':(glob)**/zz' ':()nosuch' \
         ':(attr:foo)zz' ':(prefix:0)nosuch' ':(prefix:0,icase)nosuch' '::nosuch' ':!b.c' ':/!b.c'; do
  same stash push -u "$p" a.c
  same stash push "$p" a.c
done
same stash push -u ':!b.c' ':!zz'
for o in --icase-pathspecs --noglob-pathspecs --glob-pathspecs --literal-pathspecs; do
  same $o stash push -u 'zz*' a.c
  same $o stash push -u :/nosuch a.c
  same $o stash push 'zz*' a.c
  same $o -C d stash push -u x.c
done
same -C d stash push -u x.c nosuch
same -C d stash push -u ../a.c ../nosuch
same -C d stash push -u '*.c' 'n*'
same -C d stash push -u ':(icase)N*' x.c
same -C d stash push -u . nosuch
same -C d stash push -u ./x.c ../d/../zz/

# The prefix magic itself, and the advice about nested repositories.
same add -n ':(prefix:0)a.c'
same add -n ':(prefix:0)d/*.c'
same add -n ':(prefix:2)d/nosuch'
same add -n ':(prefix:x)a.c'
same ls-files ':(prefix:0)a.c'
same add nested
same add -n nested
same add -N nested
same --no-advice add nested
same -c advice.addEmbeddedRepo=false add nested
same --no-advice stash push -u nested a.c

# A nested repository without a commit makes the add itself fail.
base=unborn
same stash push -u .
same stash push -u unborn a.c
same stash push -u a.c
same stash push -u a.c nosuch
same add .

# A failed push leaves a stash that applies once the changes are gone.
(cp -a "$out/base" "$out/p" && cd "$out/p" && ! "$ngit" stash push -q -u a.c u.c nosuch 2>/dev/null &&
 [ "$(cat a.c u.c)" = "2
u" ] && git checkout -q a.c && rm u.c && "$ngit" stash pop -q && [ "$(cat a.c u.c)" = "2
u" ]) && pass=$((pass + 1)) || { fail=$((fail + 1)); echo "FAIL pop after a failed push"; }

echo "$pass passed, $fail failed"
[ "$fail" = 0 ]
