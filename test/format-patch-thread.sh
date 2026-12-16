#!/bin/sh
# Compare format-patch threading and numbering with Git.
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
export GIT_AUTHOR_NAME=Thread GIT_AUTHOR_EMAIL=thread@example.com
export GIT_COMMITTER_NAME=Threader GIT_COMMITTER_EMAIL=threader@example.com
export GIT_AUTHOR_DATE='1700000000 +0000' GIT_COMMITTER_DATE='1700000000 +0000'
ngit="$root/bin/ngit"
git init -q "$out/r" && cd "$out/r" || exit 1
git config user.name Thread && git config user.email thread@example.com
printf root > a && git add a && git commit -q -m root
printf one >> a && git commit -qam one
printf two >> a && git commit -qam two
printf three >> a && git commit -qam three
pass=0 fail=0
norm() { sed -E 's/\.([0-9]+)\.git\./.TIME.git./g' "$1" > "$2"; }
check() {
  git format-patch --stdout "$@" >"$out/git" 2>&1; gs=$?
  "$ngit" format-patch --stdout "$@" >"$out/ngit" 2>&1; ns=$?
  norm "$out/git" "$out/g"; norm "$out/ngit" "$out/n"
  if [ "$gs" = "$ns" ] && cmp -s "$out/g" "$out/n"; then pass=$((pass+1)); else
    fail=$((fail+1)); echo "FAIL stdout $*"; diff -u "$out/g" "$out/n" | head -14
  fi
}
check_dir() {
  rm -rf "$out/p"
  git format-patch -o "$out/p" "$@" >"$out/gl" 2>&1; gs=$?
  cp -R "$out/p" "$out/gdir" 2>/dev/null || mkdir "$out/gdir"
  rm -rf "$out/p"
  "$ngit" format-patch -o "$out/p" "$@" >"$out/nl" 2>&1; ns=$?
  sed 's|.*/||' "$out/gl" >"$out/gn"; sed 's|.*/||' "$out/nl" >"$out/nn"
  for f in "$out/gdir"/*; do [ -f "$f" ] || continue; norm "$f" "$f.norm"; mv "$f.norm" "$f"; done
  for f in "$out/p"/*; do [ -f "$f" ] || continue; norm "$f" "$f.norm"; mv "$f.norm" "$f"; done
  if [ "$gs" = "$ns" ] && cmp -s "$out/gn" "$out/nn" && diff -r "$out/gdir" "$out/p" >/dev/null 2>&1; then pass=$((pass+1)); else
    fail=$((fail+1)); echo "FAIL directory $*"; diff -u "$out/gn" "$out/nn" | head -8; diff -r "$out/gdir" "$out/p" | head -12
  fi
  rm -rf "$out/gdir" "$out/p"
}
for mode in --thread --thread=shallow --thread=deep --no-thread; do
 for rev in -1 -3 -4; do check "$mode" "$rev"; done
 check "$mode" --cover-letter -3
 check_dir "$mode" -3
 check_dir "$mode" --cover-letter -3
 check "$mode" --cover-letter -1
 check_dir "$mode" --start-number=5 -3
 check_dir "$mode" --start-number=5 --cover-letter -3
 check_dir --numbered-files "$mode" --start-number=5 -3
done
for opt in '--in-reply-to=abc123' '--in-reply-to <abc123>' '--thread --in-reply-to=abc123' '--thread=deep --in-reply-to <abc123>'; do
 # Intentional word splitting for option vectors.
 check $opt -3; check $opt --cover-letter -3; check_dir $opt -3
done
for num in 2 8; do
 check --start-number="$num" -3; check --start-number "$num" --cover-letter -3
 check_dir --start-number="$num" -3; check_dir --start-number="$num" --cover-letter -3
 check -n --start-number="$num" -3
 check_dir --numbered-files --start-number="$num" -3
 check_dir --numbered-files --start-number="$num" --cover-letter -3
done
check --thread --start-number=3 -1
check_dir --numbered-files -4
for value in true false shallow deep; do
 git config format.thread "$value"
 check -3
 check --cover-letter -3
done
git config --unset format.thread
for value in true false shallow deep; do
 git config format.thread "$value"
 "$ngit" format-patch --stdout -3 >"$out/ngit"
 git format-patch --stdout -3 >"$out/git"
 norm "$out/git" "$out/g"; norm "$out/ngit" "$out/n"
 if cmp -s "$out/g" "$out/n"; then pass=$((pass+1)); else fail=$((fail+1)); echo "FAIL config format.thread=$value"; fi
 git config --unset format.thread
done
# Command line over format.thread, boolean spellings, and the shallow
# rule with a cover letter (rev.nr > 1 counts --start-number).
for value in off no 0 1 yes on SHALLOW Deep; do
 git config format.thread "$value"
 check -3; check --cover-letter -3
 git config --unset format.thread
done
git config format.thread deep
check --thread -3; check --no-thread -3; check --thread=shallow --cover-letter -3
check_dir --no-thread --cover-letter -3
git config --unset format.thread
git config format.thread true
check --thread=deep -3; check --no-thread --in-reply-to=abc -3
git config --unset format.thread
for start in 1 2 5; do
 check --thread --cover-letter --in-reply-to=abc --start-number=$start -3
 check --thread=deep --cover-letter --in-reply-to=abc --start-number=$start -3
 check --thread --cover-letter --start-number=$start -4
done
check "--in-reply-to= <<abc@example.com>> " --thread -3
check --in-reply-to='a>b@x' --thread=deep --cover-letter -3
check --thread --in-reply-to=abc -1
check_dir --thread=deep --cover-letter --in-reply-to=abc -4
check_dir --thread --numbered-files --cover-letter -4
# OPT_INTEGER parsing of --start-number, negatives turned into 1, and
# the --no- forms.
for v in abc '' ' 3' +3 '3 ' 3k -2 -0 0; do
 check "--start-number=$v" -2
done
check --start-number -2 --cover-letter -2
check --start-number=0 --cover-letter -2
check --start-number=4 --no-start-number -2
check --in-reply-to=abc --no-in-reply-to -2
check_dir --numbered-files --no-numbered-files -2
echo "format-patch-thread: $pass passed, $fail failed"
[ "$fail" -eq 0 ]
