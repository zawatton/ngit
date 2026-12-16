#!/bin/sh
# format-patch --base parity with Git 2.47.3.
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE='1700000000 +0000' GIT_COMMITTER_DATE='1700000000 +0000'
ngit="$root/bin/ngit"
git init -q -b main "$out/repo" && cd "$out/repo" || exit 1
mkdir -p "$out/home" "$out/xdg"
n=0
commit() { n=$((n + 1)); GIT_AUTHOR_DATE="17000000$n +0000" GIT_COMMITTER_DATE="17000000$n +0000" git commit -q "$@"; }
printf 'root\n' > root && git add root && commit -m root
base=$(git rev-parse HEAD)
printf 'prerequisite\n' > added && git add added && commit -m prerequisite-file
printf '\000binary\377\n' > blob && git add blob && commit -m prerequisite-binary
printf 'mode\n' > modefile && chmod +x modefile && git add modefile && commit -m prerequisite-mode
chmod -x modefile && commit -am prerequisite-mode-change
git branch upstream HEAD
printf 'patch one\n' >> root && commit -am 'patch one'
printf 'patch two\n' >> root && commit -am 'patch two'
printf 'patch three\n' >> root && commit -am 'patch three'
git branch -q topic HEAD
git branch --set-upstream-to=upstream main >/dev/null

pass=0 fail=0
check() {
  git "$@" >"$out/git" 2>"$out/git-err"; gs=$?
  "$ngit" "$@" >"$out/ngit" 2>"$out/ngit-err"; ns=$?
  if [ "$gs" = "$ns" ] && cmp -s "$out/git" "$out/ngit" && cmp -s "$out/git-err" "$out/ngit-err"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL $* (git=$gs ngit=$ns)"
    diff -u "$out/git" "$out/ngit" | head -8
    diff -u "$out/git-err" "$out/ngit-err" | head -4
  fi
}
check_dir() {
  rm -rf "$out/git-dir" "$out/ngit-dir"
  git format-patch -o "$out/git-dir" "$@" >"$out/git" 2>"$out/git-err"; gs=$?
  "$ngit" format-patch -o "$out/ngit-dir" "$@" >"$out/ngit" 2>"$out/ngit-err"; ns=$?
  sed 's|.*/||' "$out/git" > "$out/git-list"
  sed 's|.*/||' "$out/ngit" > "$out/ngit-list"
  if [ "$gs" = "$ns" ] && cmp -s "$out/git-list" "$out/ngit-list" &&
     cmp -s "$out/git-err" "$out/ngit-err" && diff -r "$out/git-dir" "$out/ngit-dir" >/dev/null; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL output directory $* (git=$gs ngit=$ns)"
    diff -u "$out/git" "$out/ngit" | head -8
    diff -r "$out/git-dir" "$out/ngit-dir" | head -12
  fi
}
# At least 60 byte-for-byte stdout/stderr and exit-status comparisons.
for range in -1 -2 -3 HEAD~3..HEAD topic~3..topic; do
  check format-patch --stdout --base="$base" "$range"
  check format-patch --stdout --base "$base" "$range"
  check format-patch --stdout --base="$base" --cover-letter "$range"
  check format-patch --stdout --base="$base" -n "$range"
  check format-patch --stdout --base="$base" -N "$range"
  check format-patch --stdout --no-base "$range"
  check -c format.useAutoBase=false format-patch --stdout "$range"
  check -c format.useAutoBase=true format-patch --stdout --base="$base" "$range"
done
check format-patch --stdout --base=auto -2
check format-patch --stdout --base=auto --cover-letter -2
check format-patch --stdout --base=auto -1
check -c format.useAutoBase=true format-patch --stdout -2
check -c format.useAutoBase=whenAble format-patch --stdout -2
check -c format.useAutoBase=true format-patch --stdout --no-base -2
check format-patch --stdout --base="$base" -- -f
check format-patch --stdout --base=missing -1
check format-patch --stdout --base=HEAD -2
check_dir --base="$base" --cover-letter -2
check_dir --base="$base" -2
check format-patch --stdout --base="$base" -n -2
check format-patch --stdout --base="$base" -N -2
check format-patch --stdout --base="$base" --cover-letter --no-base -2
check -c format.useAutoBase=whenAble format-patch --stdout --no-base -2
check format-patch --stdout --base="$base" -1
check format-patch --stdout --base="$base" -2
check format-patch --stdout --base="$base" -3
check format-patch --stdout --base="$base" --cover-letter -3
check_dir --base=auto -3
root_commit=$(git rev-list --max-parents=0 HEAD)
check format-patch --stdout --base="$root_commit" "$root_commit^!"
check format-patch --stdout --base="$root_commit" "$root_commit^!" --cover-letter
git config --unset branch.main.remote
git config --unset branch.main.merge
check format-patch --stdout --base=auto -1
check -c format.useAutoBase=true format-patch --stdout -1
check -c format.useAutoBase=whenAble format-patch --stdout -1
# A side branch merged into the topic, a cloned upstream that moves on,
# and names that are not commits (get_base_commit, prepare_bases).
git init -q -b main "$out/up" || exit 1
(cd "$out/up" && for i in 1 2; do printf '%s\n' $i > f$i; git add f$i; commit -m up$i; done) || exit 1
git clone -q "$out/up" "$out/w" && cd "$out/w" || exit 1
git checkout -q -b topic origin/main || exit 1
for i in 3 4 5; do printf '%s\n' $i > f$i; git add f$i; commit -m c$i; done
git checkout -q -b side HEAD~2 && printf 's\n' > s && git add s && commit -m side
git checkout -q topic && git merge -q --no-edit side || exit 1
for i in 6 7; do printf '%s\n' $i > f$i; git add f$i; commit -m c$i; done
git branch -u origin/main >/dev/null || exit 1
for args in '--base=origin/main -2' '--base=origin/main~1 -2' '--base=HEAD~4 -2' \
    '--base=HEAD~3 -1' '--base=side -1' '--base=auto -2' '--base=auto -3 --cover-letter' \
    '--base=auto side~1..side' '--base=HEAD -1' '--base=HEAD~1 -1' '--base=HEAD^{tree} -1' \
    '--base=side HEAD~1..HEAD' '--base=HEAD~4 -3 --cover-letter' '--base=origin/main -6'; do
  # Intentional word splitting.
  check format-patch --stdout $args
done
(cd "$out/up" && printf '9\n' > f9 && git add f9 && commit -m up9) || exit 1
git fetch -q || exit 1
check format-patch --stdout --base=auto -2
check format-patch --stdout --base=auto --cover-letter -2
check -c format.useAutoBase=whenAble format-patch --stdout -2
git config branch.topic.merge refs/heads/gone
check format-patch --stdout --base=auto -1
check -c format.useAutoBase=whenAble format-patch --stdout -1
check -c format.useAutoBase=whenAble format-patch --stdout --base=HEAD~2 -1
echo "format-patch-base: $pass passed, $fail failed"
[ "$fail" = 0 ]
