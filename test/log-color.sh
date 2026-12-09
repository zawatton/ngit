#!/bin/sh
# log and show with --color=always must match git byte for byte on the
# cases diff.c colors specially: removed lines as one run, added lines
# checked for whitespace errors (trailing blanks and CRs, spaces before
# a tab in the indent, blank lines added at the end of the file, but not
# when the old file already ended in as many), CRLF context and removed
# lines, content lines that look like "+++"/"---" headers, missing final
# newlines, binary diffstats, and runs computed serially and in workers;
# and --graph column colors (merges, a 5-parent octopus, collapsing lines,
# a stat graph narrowed by the colored prefix), with the graph updated
# once per commit under -m and --boundary parents kept as graph columns.
# Usage: sh test/log-color.sh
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
printf 'a\nb\nc\n' > ws.txt
printf 'one\r\ntwo\r\nthree\r\n' > crlf.txt
printf 'x\ny\n' > eof.txt
printf 'p\nq\n\n' > eof2.txt
printf 'h\n--- old\n+++ new\n' > hdr.txt
printf 'no newline' > nonl.txt
printf 'a\0b' > bin.dat
seq 1 20 > many.txt
git add . && git commit -qm base || exit 1
printf 'a  \nb\t\n \tc\n\t d\n  \t  e \n \n\t\n' > ws.txt
printf 'one\r\nTWO\r\nthree\r\nfour \r\n' > crlf.txt
printf 'x\ny\n\n  \n\t\n' > eof.txt
printf 'p\nq\n\n\n' > eof2.txt
printf 'h\n--- older\n+++ newer\n++++ more\n' > hdr.txt
printf 'no newline at all' > nonl.txt
printf 'a\0c\0d' > bin.dat
seq 2 21 > many.txt
git add . && git commit -qm change || exit 1
printf 'mid\n\n' >> ws.txt
printf '\n' >> eof.txt
git add . && git commit -qm more || exit 1

pass=0 fail=0
for args in "log --color=always -p" "log --color=always -p --stat" "log --color=always --stat" \
    "show --color=always HEAD~1" "log --color=always -p -U1" "log --color=always --numstat -p"; do
  # shellcheck disable=SC2086
  git $args > "$out/g" 2>&1; gs=$?
  for mode in 0 force; do
    # shellcheck disable=SC2086
    NGIT_DIFF_PARALLEL=$mode "$ngit" $args > "$out/n" 2>&1; ns=$?
    if [ $gs = $ns ] && cmp -s "$out/g" "$out/n"; then
      pass=$((pass + 1))
    else
      fail=$((fail + 1)); echo "FAIL ($mode): $args"; diff "$out/g" "$out/n" | head -6 | cat -A
    fi
  done
done
# Graph colors: branches, a merge, an octopus merge and collapsing lines.
git checkout -qb b1 HEAD~1 && echo b1 > b1.txt && git add . && git commit -qm b1
git checkout -qb b2 main~2 && echo b2 > b2.txt && seq 1 400 > big.txt && git add . && git commit -qm b2
git checkout -qb b3 main~2 && echo b3 > b3.txt && git add . && git commit -qm b3
git checkout -q main && git merge -q --no-edit b1 >/dev/null 2>&1
git merge -q --no-edit b2 b3 >/dev/null 2>&1 || exit 1
for i in 1 2 3 4 5 6 7 8 9 10 11 12 13; do
  git checkout -qb s$i main~1 && echo $i > s$i.txt && git add . && git commit -qm s$i
done
git checkout -q main
for i in 1 2 3 4; do
  git checkout -qb o$i main~3 && echo $i > o$i.txt && git add . && git commit -qm o$i
done
git checkout -q main && git merge -q --no-edit o1 o2 o3 o4 >/dev/null 2>&1 || exit 1
for args in "log --color=always --graph --oneline --all" "log --color=always --graph --stat --all" \
    "log --color=always --graph -p" "log --color=always --graph --oneline --all --date-order" \
    "log --color=always --graph --stat -m" "log --color=always --graph --oneline -- s3.txt b1.txt" \
    "log --graph --stat -m --oneline" "log --color=always --graph --boundary main~1..main" \
    "log --graph --boundary --oneline o1~2..main"; do
  # shellcheck disable=SC2086
  git $args > "$out/g" 2>&1; "$ngit" $args > "$out/n" 2>&1
  if cmp -s "$out/g" "$out/n"; then pass=$((pass + 1))
  else fail=$((fail + 1)); echo "FAIL: $args"; diff "$out/g" "$out/n" | head -6 | cat -A; fi
done
# Without color the marker lines must not leak.
git log -p > "$out/g"; "$ngit" log -p > "$out/n"
if cmp -s "$out/g" "$out/n"; then pass=$((pass + 1)); else fail=$((fail + 1)); echo "FAIL: plain log -p"; fi
echo "log-color: $pass passed, $fail failed"
[ $fail = 0 ]
