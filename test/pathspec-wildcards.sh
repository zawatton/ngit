#!/bin/sh
# Plain wildcard pathspecs ('*.c', 'd/*'), without magic, across commands.
# Each case runs in a fresh copy of one repository for git and ngit; output,
# exit status, index and work tree must be equal.
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
ngit=${NGIT:-$root/bin/ngit}
out=$(mktemp -d "$TMPDIR/pathspec-wildcards.XXXXXX") || exit 2
trap 'rm -rf "$out"' 0
export GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/config" LC_ALL=C
export GIT_AUTHOR_DATE='1700000000 +0000' GIT_COMMITTER_DATE='1700000000 +0000'
printf '[user]\n\tname = t\n\temail = t@example.com\n' > "$out/config"
pass=0 fail=0 n=0

(mkdir "$out/base" && cd "$out/base" && git init -q . && mkdir -p d/e '?' new/sub ig/s un/a/b empty em/in &&
 for f in a.c b.c x.h java-1 'q*.c' z.c d/a.c d/e/b.c d/x.h '?/f'; do echo 1 > "$f"; done &&
 git add . && git commit -qm one &&
 for f in a.c x.h 'q*.c' z.c d/a.c d/e/b.c; do echo 2 >> "$f"; done && git commit -qam two &&
 for f in a.c java-1 x.h 'q*.c' d/a.c d/e/b.c d/x.h; do echo 3 >> "$f"; done &&
 rm b.c && echo s >> z.c && git add z.c && echo u > u.c && echo n > new/n.c && echo k > new/k.h &&
 echo s > new/sub/s.c && echo f > un/a/b/f.c && printf '%s\n' '*.o' ig/ > .gitignore &&
 echo o > o.o && echo x > ig/s/f && ln -s d ln) || exit 2

same() { # DIR COMMAND...
  sub=$1; shift; n=$((n + 1))
  for s in g n; do
    [ $s = g ] && bin=git || bin=$ngit
    cp -a "$out/base" "$out/w"
    (cd "$out/w/$sub" && "$bin" "$@" > "$out/$s.o" 2> "$out/$s.e" < /dev/null; echo "rc $?" >> "$out/$s.o")
    (cd "$out/w" && git status --porcelain -uall --ignored; git ls-files -s; git rev-parse HEAD; git stash list
     find . -path ./.git -prune -o -print | sort) > "$out/$s.s" 2>&1
    mv "$out/w" "$out/w$n$s"
  done
  if cmp -s "$out/g.o" "$out/n.o" && cmp -s "$out/g.e" "$out/n.e" && cmp -s "$out/g.s" "$out/n.s"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL in $sub: $*"
    diff "$out/g.o" "$out/n.o"; diff "$out/g.e" "$out/n.e"; diff "$out/g.s" "$out/n.s"
  fi
}

for p in '*.c' 'd/*' 'java-*' '[ab].c' 'q\*.c' '*.zzz' 'new/*'; do
  for sub in . d; do
    same $sub diff -- "$p"
    same $sub status --short -- "$p"
    same $sub add -- "$p"
  done
  same . diff --stat HEAD~1 HEAD -- "$p"
  same . status --short -uall --ignored -- "$p"
  same . add -u -- "$p"
  same . commit -qm x -- "$p"
  same . checkout HEAD~1 -- "$p"
  same . restore -- "$p"
  same . log --format=%s -- "$p"
  same . grep -n 1 -- "$p"
  same . stash push -- "$p"
  same . clean -nd -- "$p"
done
# Exclusions, several arguments, a file whose name is the pattern.
same . diff --name-only -- '*.c' ':!d/*'
same . grep -c 1 -- '*.c' ':!d/*'
same . add -u -- ':!*.c'
same . checkout -- 'empty/zz/*' ':!x'
same . stash push -- nosuch1 'a.c' 'nosuch2/'
same . diff --name-only -- '?' a.c
same d diff --name-only -- '../*.h'
# Ignored directories appear only when a file in them matches.
for p in '*.c' '*f' ig/nosuch ig/s ':!ig'; do same . status --short --ignored -- "$p"; done
# The warning about a missing literal directory.
for p in 'd/nosuch/*' 'nosuch/*' 'd/a.c/*' 'ln/zz/*' 'ig/zz/*' 'd/nosuch/'; do
  same . status --short -- "$p"; same . ls-files -o -- "$p"; same . clean -nd -- "$p"; same . add -n -- "$p"
done
# add: paths beyond a symbolic link, untracked names with -u, intent to add.
same . add ln/a.c
same . add -u o.o
same . add -u -- o.o '*.c'
same . add -u -- '*.zzz' a.c
same . add -- '*.c' '*.zzz'
same d add nosuch
same . add -N -v -- '*.c'
same . add -N d
# clean: glob magic removes a directory whole only for a matching file.
for p in ':(glob)un/*' ':(glob)*/*' ':(glob)ig/*' ':(glob)new/*' ':(glob)un/a' ':(glob)*/' 'un/*'; do
  same . clean -fdx -- "$p"
done
echo "pathspec-wildcards: $pass passed, $fail failed"
[ $fail = 0 ]
