#!/bin/sh
# Patches and diffstats computed by forked workers
# (ngit-diff--parallel-texts) must be byte-identical to git and to a
# serial run: show, log, two-tree and work-tree diff over commits mixing
# modified, added, deleted, renamed, binary, mode, symlink, quoted-name
# and large files.  NGIT_DIFF_PARALLEL=force splits
# any run into three workers even on one CPU, and the test checks through
# NGIT_DIFF_PARALLEL_LOG that the workers really ran.
# Usage: sh test/diff-parallel.sh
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
mkdir -p d/e "sp ace"
i=0
while [ $i -lt 30 ]; do
  seq 1 $((i * 40 + 5)) > "d/f$i.txt"; i=$((i + 1))
done
seq 1 60000 > big.txt
printf 'a\0b\n' > bin.dat
printf '#!/bin/sh\n' > run.sh
echo old > "sp ace/n.txt"
printf 'caf\303\251\n' > "d/e/caf$(printf '\303\251').txt"
ln -s d/f1.txt link
git add . && git commit -qm base || exit 1
i=0
while [ $i -lt 30 ]; do
  case $((i % 3)) in
    0) sed -i "s/^$((i + 2))\$/changed $i/" "d/f$i.txt" ;;
    1) echo "tail $i" >> "d/f$i.txt" ;;
    2) sed -i '1d' "d/f$i.txt" ;;
  esac
  i=$((i + 1))
done
sed -i 's/^30000$/middle/' big.txt
printf 'a\0c\n' > bin.dat
chmod +x run.sh
echo new >> "sp ace/n.txt"
echo more >> "d/e/caf$(printf '\303\251').txt"
git rm -qf d/f29.txt
git mv d/f28.txt d/moved.txt
seq 1 50 > added.txt
ln -sf d/f2.txt link
git add -A && git commit -qm change || exit 1
cp d/f5.txt d/copy5.txt && echo copy >> d/f6.txt && git add -A && git commit -qm copy || exit 1
# Unstaged edits: work-tree diffstats count unstored bytes.
i=0
while [ $i -lt 12 ]; do echo "wt $i" >> "d/f$i.txt"; i=$((i + 1)); done

pass=0 fail=0
for args in "show HEAD~1" "show HEAD~1 --stat --patch" "log -p" "log -p --follow -- d/moved.txt" \
    "show -M HEAD~1" "log -p --no-renames -2" "diff HEAD~2 HEAD" "log -p --stat" \
    "show --stat HEAD~1" "show --numstat HEAD~1" "log --shortstat" \
    "diff --stat HEAD~2 HEAD" "diff --numstat HEAD~2" "diff --stat" "diff"; do
  # shellcheck disable=SC2086
  git $args > "$out/g" 2>&1; gs=$?
  for mode in force 0; do
    rm -f "$out/log"
    # shellcheck disable=SC2086
    NGIT_DIFF_PARALLEL=$mode NGIT_DIFF_PARALLEL_LOG="$out/log" "$ngit" $args > "$out/n" 2>&1; ns=$?
    if [ $gs = $ns ] && cmp -s "$out/g" "$out/n"; then
      pass=$((pass + 1))
    else
      fail=$((fail + 1)); echo "FAIL ($mode): $args"; diff "$out/g" "$out/n" | head -6
    fi
    ran=$(grep -q '^ok' "$out/log" 2>/dev/null && echo yes || echo no)
    if grep -q '^fallback' "$out/log" 2>/dev/null; then
      fail=$((fail + 1)); echo "FAIL: workers fell back to serial ($mode): $args"
    fi
    case "$mode,$args" in
      force,show\ HEAD~1*|force,log\ -p|force,show\ -M*|force,show\ --*stat*|force,log\ --shortstat|\
      force,diff\ HEAD~2\ HEAD|force,diff\ --*stat*)
        [ $ran = yes ] || { fail=$((fail + 1)); echo "FAIL: workers did not run: $args"; } ;;
      0,*) [ $ran = no ] || { fail=$((fail + 1)); echo "FAIL: workers ran with 0: $args"; } ;;
    esac
  done
done
echo "diff-parallel: $pass passed, $fail failed"
[ $fail = 0 ]
