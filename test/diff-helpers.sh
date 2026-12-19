#!/bin/sh
# diff.<driver>.textconv, diff.<driver>.command, diff.external and
# GIT_EXTERNAL_DIFF against Git: output, exit status and what the programs see.
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
ngit=${NGIT:-$root/bin/ngit}
if [ $# = 0 ]; then
  # The sections share nothing, so they run side by side.
  logs=$(mktemp -d "$TMPDIR/diff-helpers.XXXXXX") || exit 2
  trap 'rm -rf "$logs"' 0
  for part in trees programs history files; do
    (sh "$0" "$part" > "$logs/$part" 2>&1; echo $? > "$logs/$part.rc") &
  done
  wait
  cat "$logs/trees" "$logs/programs" "$logs/history" "$logs/files"
  [ "$(cat "$logs"/*.rc | sort -u)" = 0 ]
  exit
fi
out=$(mktemp -d "$TMPDIR/diff-helpers.XXXXXX") || exit 2
trap 'rm -rf "$out"' 0
export GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/config" LC_ALL=C
export GIT_AUTHOR_DATE='1700000000 +0000' GIT_COMMITTER_DATE='1700000000 +0000'
mkdir "$out/tmp" && TMPDIR=$out/tmp && export TMPDIR
printf '[user]\n\tname = t\n\temail = t@example.com\n' > "$out/config"
pass=0 fail=0

# The converter prints its argument's kind; the differ prints its arguments,
# environment and the contents of temporary files.
cat > "$out/up.sh" <<'S'
#!/bin/sh
case $1 in */git-blob-*/*) echo "temp ${1##*/}";; *) echo "file $1";; esac
tr 'a-z\0' 'A-Z@' < "$1"
S
cat > "$out/ext.sh" <<'S'
#!/bin/sh
echo "EXT $# $GIT_DIFF_PATH_COUNTER/$GIT_DIFF_PATH_TOTAL prefix=$GIT_PREFIX in ${PWD##*/}"
for a; do
  case $a in */git-blob-*/*) a="temp ${a##*/} $(tr '\0\n' '@,' < "$a")";; esac
  printf '<%s>\n' "$a"
done
exit ${EXTRC:-0}
S
chmod +x "$out/up.sh" "$out/ext.sh"
(mkdir "$out/r" && cd "$out/r" && git init -q -b main . && mkdir d &&
 printf '%s\n' '*.b diff=bin' '*.t diff=tx' '*.e diff=ext' '*.n -diff' '*.y diff' '*.bad diff=bad' \
   '*.cs diff=const' '*.crlf diff=tx text eol=crlf' '*.q diff=quote' 'sp* diff=ext' > .gitattributes &&
 printf 'one\0\ntwo\n' > a.b && printf 'l1\nl2\nl3\nl4\nl5\nl6\nl7\nl8\nl9\n' > m.t &&
 for f in d/s.t d/x.e x.e gone.t plain k.cs ty.t ty.e ren.t mode.t mode.e rene.e v.n w.y 'sp ace'; do cp m.t "$f"; done &&
 echo q > z.bad && echo a > a.q && printf 'a\nb\n' > c.crlf && git add . && git commit -qm one &&
 printf 'one\0\nthree\n' > a.b && sed -i s/l5/L5/ m.t &&
 sed -i s/l5/five/ d/s.t d/x.e x.e plain k.cs v.n w.y 'sp ace' && echo b > a.q && printf 'a\nc\n' > c.crlf &&
 git rm -q gone.t && git mv ren.t ren2.t && echo l10 >> ren2.t && git mv rene.e rene2.e && echo l10 >> rene2.e &&
 echo new > new.t && echo 'other words' > new.e && chmod +x mode.t mode.e && rm ty.t ty.e &&
 ln -s plain ty.t && ln -s plain ty.e && echo bad > z.bad && git add . && git commit -qm two &&
 git config diff.bin.textconv "$out/up.sh" && git config diff.tx.textconv "$out/up.sh" &&
 git config diff.ext.command "$out/ext.sh" && git config diff.const.textconv 'echo same; true' &&
 git config diff.bad.textconv 'exit 3;' && git config diff.quote.textconv "sed 's/^/a b: /'" &&
 git branch side HEAD~1 && git checkout -q side && sed -i s/l5/side/ m.t x.e && printf 'one\0\nside\n' > a.b &&
 git commit -qam side && cp -a "$out/r" "$out/c" && git checkout -q main &&
 sed -i s/L5/work/ m.t && sed -i s/five/work/ x.e d/s.t d/x.e k.cs && printf 'one\0\nwork\n' > a.b &&
 git add d/x.e && printf 'a\r\nw\r\n' > c.crlf && cd "$out/c" && { git merge -q main > /dev/null 2>&1; true; }) || exit 2
(cp -a "$out/c" "$out/m" && cd "$out/m" && for f in m.t x.e; do
   printf 'l1\nl2\nl3\nl4\nboth\nl6\nl7\nl8\nl9\n' > $f; done && printf 'one\0\nboth\n' > a.b &&
 git add -A && git commit -qm merged) || exit 2
mkdir "$out/plain" && cp "$out/r/m.t" "$out/plain/1.t" && cp "$out/r/ren2.t" "$out/plain/2.t" && cp "$out/r/v.n" "$out/plain/1.n" && cp "$out/r/m.t" "$out/plain/2.n" &&
 cp "$out/r/x.e" "$out/plain/1.e" && cp "$out/r/m.t" "$out/plain/2.e"

in=r
same() { # COMMAND...
  for c in git "$ngit"; do
    (cd "$out/$in" && "$c" "$@" < /dev/null; echo "rc $?") 2>&1 |
      sed 's,git-blob-[^/]*,git-blob-X,g' > "$out/${c##*/}.o"
  done
  # Standard error may come before or after buffered output.
  if cmp -s "$out/git.o" "$out/ngit.o" ||
     { grep -q '^\(fatal\|error\):' "$out/git.o" && sort "$out/git.o" > "$out/g.s" &&
       sort "$out/ngit.o" > "$out/n.s" && cmp -s "$out/g.s" "$out/n.s"; }; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL in $in: ${EXTRC:+EXTRC=$EXTRC }$*"; diff "$out/git.o" "$out/ngit.o"
  fi
}

# z.bad fails, so the whole tree is compared without it.
all="HEAD~1 HEAD -- . :!z.bad"
case $1 in trees)
for o in '' -R --stat '--stat -p' '--raw -p' -w -M '-M -C' --no-renames --color --word-diff -W -U0 --inter-hunk-context=3 \
         --no-textconv --no-ext-diff '--no-ext-diff --no-textconv' -a --full-index --binary -D --line-prefix=': ' \
         --exit-code --quiet '--exit-code --stat' --name-status --numstat --check '-B' '--src-prefix=x/' --color-moved \
         --summary --shortstat --output-indicator-new=n; do
  same diff $o $all
done
for p in z.bad a.b m.t x.e plain k.cs ty.t ty.e mode.e mode.t v.n w.y c.crlf a.q 'sp ace' new.e new.t gone.t; do
  same diff HEAD~1 HEAD -- "$p"
  same diff --exit-code HEAD~1 HEAD -- "$p"
  same diff --quiet HEAD~1 HEAD -- "$p"
done

# The work tree: the programs read its files directly.
same diff; same diff -R; same diff HEAD; same diff --cached; same diff --cached HEAD~1 -- . :!z.bad
same diff HEAD~1 -- . :!z.bad; same diff -- c.crlf; same -C d diff; same -C d diff --relative; same -C d diff -- ../x.e

;; programs)
# Exit codes of the external diff.
for rc in 0 1 2; do
  export EXTRC=$rc
  for t in false true; do for o in '' --exit-code --quiet; do
    same -c diff.ext.trustExitCode=$t diff $o HEAD~1 HEAD -- x.e
    same -c diff.ext.trustExitCode=$t diff $o HEAD~1 HEAD -- x.e plain
  done; done
done
unset EXTRC

# Programs that cannot run, and shell commands.
for c in /nonexist nonexist-program '' 'exit 1;' 'echo "a b"' "printf '%s,'" 'kill -9 $$;'; do
  same -c "diff.ext.command=$c" diff HEAD~1 HEAD -- x.e plain
  same -c "diff.tx.textconv=$c" diff HEAD~1 HEAD -- m.t plain
done
same -c diff.ext.textconv="$out/up.sh" -c diff.ext.command= diff --no-ext-diff HEAD~1 HEAD -- x.e
same -c diff.default.textconv="$out/up.sh" diff HEAD~1 HEAD -- plain x.e ty.t
same -c diff.default.command="$out/ext.sh" diff HEAD~1 HEAD -- plain x.e
same -c diff.external="$out/ext.sh" diff $all
same -c diff.external="$out/ext.sh" diff --no-ext-diff HEAD~1 HEAD -- m.t
same -c diff.external="$out/ext.sh" show --format=%s -- m.t
same -c diff.external="$out/ext.sh" -c diff.trustExitCode=true diff --exit-code HEAD~1 HEAD -- m.t
GIT_EXTERNAL_DIFF="$out/ext.sh" same diff $all
GIT_EXTERNAL_DIFF="$out/ext.sh" GIT_EXTERNAL_DIFF_TRUST_EXIT_CODE=1 same diff --exit-code HEAD~1 HEAD -- m.t
GIT_EXTERNAL_DIFF= same diff HEAD~1 HEAD -- m.t

;; history)
# log and show convert, and run an external diff only on request.
for o in '' --ext-diff --no-textconv '--ext-diff --no-textconv' '--stat --ext-diff' '--color --ext-diff' '--reverse --ext-diff' \
         "--line-prefix=| --ext-diff" '--ext-diff --color-moved'; do
  same log -p $o --format=%s main -- . :!z.bad
  same show $o --format=%s main -- . :!z.bad
done
same log -p --ext-diff --graph --format=%s main -- x.e m.t
for o in '-i -Gl5' '-i -SLine' '-i -SL5' '-SL5' '-G^L5$' '-STHREE' '-GTHREE' '-Gl5'; do
  same log $o --format=%s main -- . :!z.bad; same log --no-textconv $o --format=%s main -- . :!z.bad
  case $o in -i*) continue;; esac
  same log -p $o --format=%s main -- . :!z.bad; same diff --name-only $o $all
done
same format-patch --stdout -1 main -- m.t x.e
same format-patch --stdout --textconv -1 main -- m.t x.e
same format-patch --stdout --ext-diff -1 main -- m.t x.e
same show main:m.t; same show --textconv main:m.t; same show --textconv main:a.b; same show --textconv main:plain
same cat-file --textconv main:m.t; same cat-file --textconv main:plain; same cat-file --textconv main:z.bad
same cat-file -p main:m.t
same blame -s main -- m.t; same blame -s --no-textconv main -- m.t; same blame -s --textconv main -- ren2.t
for o in --textconv --no-textconv '--textconv -n -i' '--textconv -c' '--textconv -l' '--textconv --cached'; do
  same grep $o THREE -- . :!z.bad; same grep $o 'L[0-2]$' -- . :!z.bad; same grep $o TWO main -- . :!z.bad; same grep $o 'file\|temp' -- . :!z.bad
done
same commit --dry-run -v; same commit --dry-run -v -v

# --output: the text goes to the file, the program writes to standard output.
for c in git "$ngit"; do
  (cd "$out/r" && "$c" diff --output="$out/o" HEAD~1 HEAD -- m.t x.e plain; echo "rc $?"; cat "$out/o"
   "$c" log -1 -p --ext-diff --format=%s --output="$out/o" main -- m.t x.e plain; echo "rc $?"; cat "$out/o") > "$out/o.${c##*/}" 2>&1
done
if cmp -s "$out/o.git" "$out/o.ngit"; then pass=$((pass + 1))
else fail=$((fail + 1)); echo "FAIL --output"; diff "$out/o.git" "$out/o.ngit"; fi

;; files)
# Two files.
for o in '' --exit-code --quiet --no-textconv --no-ext-diff --stat; do
  same diff --no-index $o "$out/plain/1.t" "$out/plain/2.t"; same diff --no-index $o m.t new.t
  same diff --no-index $o x.e new.e; same diff --no-index $o ../plain/1.t ../plain/2.t
  same diff --no-index $o /dev/null x.e; same diff --no-index $o k.cs m.t
done
same diff --no-index "$out/plain/1.n" "$out/plain/2.n"; same diff --no-index "$out/plain/1.e" "$out/plain/2.e"
same diff --no-index ../plain d; GIT_EXTERNAL_DIFF="$out/ext.sh" same diff --no-index d ../plain
GIT_EXTERNAL_DIFF="$out/ext.sh" same diff --no-index m.t x.e; same diff --no-index --stat -p ../plain d
same -C d diff --no-index s.t x.e; same -C d diff --no-index x.e s.t

# Conflicts and merges.
in=c
for o in '' --no-textconv --no-ext-diff --cached -- --name-only; do same diff $o; done
in=m
for o in '' -m --cc -c --first-parent --no-textconv '--cc --ext-diff' '-m --ext-diff'; do
  same show $o --format=%s HEAD -- m.t x.e a.b; same log -1 -p $o --format=%s -- m.t x.e a.b
done

;; *) echo "unknown section $1"; exit 2;; esac

# Nothing may stay in the temporary directory.
if [ -z "$(ls "$out/tmp")" ]; then pass=$((pass + 1)); else fail=$((fail + 1)); echo "FAIL temporary files"; ls "$out/tmp"; fi

echo "$1: $pass passed, $fail failed"
[ "$fail" = 0 ]
