#!/bin/sh
# Compare history formatting and format-patch edge cases with Git 2.47.3.
# Usage: TMPDIR=/tmp NGIT_NELISP=... NGIT_NELISP_ROOT=... sh test/history-silent-fixes.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside the repository}"
: "${NGIT_NELISP:?set NGIT_NELISP to the NeLisp executable}"
: "${NGIT_NELISP_ROOT:?set NGIT_NELISP_ROOT to the NeLisp source tree}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
out=$(mktemp -d "${TMPDIR%/}/ngit-history-silent.XXXXXX") || exit 1
trap 'rm -rf "$out"' EXIT HUP INT TERM
case "$out/" in "$root/"*) echo 'history-silent-fixes: TMPDIR must be outside repository'; exit 1;; esac
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
unset GIT_NOTES_REF GIT_NOTES_DISPLAY_REF
export NGIT_NELISP_ROOT
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$HOME" "$XDG_CONFIG_HOME" "$out/repo" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE='1700000000 +0000' GIT_COMMITTER_DATE='1700000000 +0000'
git init -q -b main "$out/repo" || exit 1
cd "$out/repo" || exit 1
printf 'old\n' >file && git add file && git commit -qm base || exit 1
base=$(git rev-parse HEAD)
printf 'new\n' >file && git commit -qam 'change subject' || exit 1
change=$(git rev-parse HEAD)
git commit --allow-empty -qm 'empty subject' || exit 1
empty=$(git rev-parse HEAD)
git notes add -m 'default note text' "$change" || exit 1
git notes --ref=refs/notes/extra add -m 'extra note text' "$empty" || exit 1
git notes --ref=refs/notes/extra add -f -m 'extra note on change' "$change" || exit 1
blob=$(printf 'not a commit\n' | git hash-object -w --stdin) || exit 1
git notes add -m 'blob note' "$blob" || exit 1
printf 'subject  \n\nbody -- \n-- \nsecond\tline  \n\n' >"$out/whitespace-message"
whitespace=$(git -c user.name=Test -c user.email=test@example.com commit-tree \
  "$(git rev-parse "$base^{tree}")" -p "$base" -F "$out/whitespace-message") || exit 1
printf '\n\n' >"$out/empty-message"
empty_message=$(git -c user.name=Test -c user.email=test@example.com commit-tree \
  "$(git rev-parse "$base^{tree}")" -p "$base" -F "$out/empty-message") || exit 1
# A noted commit with a moved block and a new blank line at EOF: its colored
# diff depends on the color flags format-patch binds around the notes diff.
git checkout -q -b colors "$base" || exit 1
printf 'alpha line number one\nbravo line number two\ncharlie line number three\ndelta line number four\necho line number five\nfoxtrot line number six\n' >moved
git add moved && git commit -qm 'moved base' || exit 1
printf 'delta line number four\necho line number five\nfoxtrot line number six\nalpha line number one\nbravo line number two\ncharlie line number three\n\n' >moved
git commit -qam 'move a block' || exit 1
colors=$(git rev-parse HEAD)
git notes add -m 'color note' "$colors" || exit 1
git checkout -q main || exit 1
if [ "${NGIT_SKIP_ELC_BUILD:-0}" != 1 ]; then
  sh "$root/tools/build-elc.sh" >/dev/null || exit 1
fi

run_ngit() {
  "$root/bin/ngit" "$@"
}
pass=0 fail=0
check() {
  label=$1; shift
  git "$@" >"$out/git.out" 2>"$out/git.err"; gs=$?
  run_ngit "$@" >"$out/ngit.out" 2>"$out/ngit.err"; ns=$?
  if [ "$gs" -eq "$ns" ] && cmp -s "$out/git.out" "$out/ngit.out" && cmp -s "$out/git.err" "$out/ngit.err"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL $label (git/ngit $gs/$ns): $*"
    diff -au "$out/git.out" "$out/ngit.out" | head -12
    diff -u "$out/git.err" "$out/ngit.err" | head -8
  fi
}

# Empty commits, mixed ranges, output destination, and presentation switches.
for rev in "$empty" "$change" "$base..$empty" "$base..$change" "$change..$empty"; do
  case "$rev" in *..*) selected=$rev;; *) selected="-1 $rev";; esac
  check "format-patch stdout $rev" format-patch --stdout $selected
  check "format-patch numbered $rev" format-patch --stdout -n $selected
  check "format-patch keep-subject $rev" format-patch --stdout -k $selected
  check "format-patch keep-subject long $rev" format-patch --stdout --keep-subject $selected
  check "format-patch no-stat $rev" format-patch --stdout --no-stat $selected
done
for rev in "$empty" "$change" "$base..$empty" "$base..$change" "$change..$empty"; do
  case "$rev" in *..*) selected=$rev;; *) selected="-1 $rev";; esac
  check "format-patch no-stat and notes $rev" format-patch --stdout --no-stat --notes $selected
  check "format-patch keep-subject and notes $rev" format-patch --stdout -k --notes $selected
  check "format-patch no-stat and keep-subject $rev" format-patch --stdout --no-stat -k $selected
  check "format-patch explicitly unnumbered $rev" format-patch --stdout -N $selected
done
check 'format-patch keep-subject numbered conflict' format-patch --stdout -k -n -1 "$change"
check 'format-patch notes default ref' format-patch --stdout --notes -1 "$change"
check 'format-patch notes empty commit' format-patch --stdout --notes -1 "$empty"
check 'format-patch notes extra ref' format-patch --stdout --notes=refs/notes/extra -1 "$change"
check 'format-patch notes absent ref' format-patch --stdout --notes=refs/notes/extra -1 "$base"
check 'format-patch multiple note refs' format-patch --stdout --notes=refs/notes/commits --notes=refs/notes/extra -1 "$change"
check 'format-patch disabled notes' format-patch --stdout --notes --no-notes -1 "$change"
check 'format-patch notes stat placement' format-patch --stdout --notes --stat -1 "$change"
check 'format-patch notes stat colored' format-patch --stdout -1 --notes --stat --color=always "$change"
check 'format-patch empty notes stat colored' format-patch --stdout -1 --notes --stat --color=always "$empty"
check 'format-patch notes no-stat colored' format-patch --stdout -1 --notes --no-stat --color=always "$change"
check 'format-patch empty notes no-stat colored' format-patch --stdout -1 --notes --no-stat --color=always "$empty"
check 'format-patch notes dirstat colored' format-patch --stdout -1 --notes --dirstat --color=always "$change"
check 'format-patch empty notes dirstat colored' format-patch --stdout -1 --notes --dirstat --color=always "$empty"
check 'format-patch empty notes no-stat' format-patch --stdout --notes --no-stat -1 "$empty"
check 'format-patch notes color moved' format-patch --stdout -1 --notes --color=always --color-moved "$colors"
check 'format-patch notes color moved no-stat' format-patch --stdout -1 --notes --no-stat --color=always --color-moved=zebra "$colors"
check 'format-patch notes color blank eof' format-patch --stdout -1 --notes --color=always "$colors"
check 'format-patch notes color blank eof stat' format-patch --stdout -1 --notes --stat --color=always "$colors"
git format-patch --output="$out/one.patch" -1 "$empty" >"$out/git-file.out" 2>"$out/git-file.err"; gs=$?
mv "$out/one.patch" "$out/git-one.patch" 2>/dev/null || :
run_ngit format-patch --output="$out/one.patch" -1 "$empty" >"$out/ngit-file.out" 2>"$out/ngit-file.err"; ns=$?
if [ "$gs" -eq "$ns" ] && cmp -s "$out/git-one.patch" "$out/one.patch" && cmp -s "$out/git-file.out" "$out/ngit-file.out" && cmp -s "$out/git-file.err" "$out/ngit-file.err"; then pass=$((pass + 1))
else fail=$((fail + 1)); echo 'FAIL format-patch --output file mode/content'; fi
mkdir "$out/repo/output-dir" || exit 1
cd "$out/repo/output-dir" || exit 1
git format-patch -o patches -1 "$empty" >"$out/git-dir.out" 2>"$out/git-dir.err"; gs=$?
mkdir "$out/git-patches" 2>/dev/null || :
cp -R patches/. "$out/git-patches/" 2>/dev/null || :
rm -rf patches
run_ngit format-patch -o patches -1 "$empty" >"$out/ngit-dir.out" 2>"$out/ngit-dir.err"; ns=$?
if [ "$gs" -eq "$ns" ] && cmp -s "$out/git-dir.out" "$out/ngit-dir.out" && cmp -s "$out/git-dir.err" "$out/ngit-dir.err" && diff -r "$out/git-patches" patches >/dev/null; then pass=$((pass + 1))
else fail=$((fail + 1)); echo 'FAIL format-patch output directory mode/content'; fi
cd "$out/repo" || exit 1
check 'log stored whitespace full body' log -1 --format='%B' "$whitespace"
check 'show stored whitespace body' show --format='%b' "$whitespace"
check 'format-patch stored whitespace' format-patch --stdout -1 "$whitespace"
check 'format-patch empty message' format-patch --stdout -1 "$empty_message"
check 'log email empty message' log -1 --format=email "$empty_message"

# Pretty formats and notes behavior. Multiple refs and environment/config
# selectors exercise the same note lookup paths used by log/show.
for fmt in medium full fuller email raw '%B' '%b' '%s' oneline short '%N'; do
  for rev in "$change" "$empty" "$whitespace" "$empty_message"; do
    check "log pretty $fmt $rev" log --format="$fmt" "$rev"
    check "show pretty $fmt $rev" show --format="$fmt" "$rev"
  done
done
for opt in '' '--notes' '--no-notes' '--notes=refs/notes/extra'; do
  check "log notes $opt" log --format=medium $opt "$base..$empty"
  check "show notes $opt" show --format=medium $opt "$empty"
done
check 'log plain default format' log -1 "$change"
check 'show plain default format' show "$change"
check 'log show-notes normal format' log --show-notes -1 "$change"
check 'log oneline notes' log --oneline --notes -1 "$change"
check 'log short notes' log --format=short --notes -1 "$change"
check 'log explicit combined refs' log --notes=refs/notes/commits --notes=refs/notes/extra --format=full -1 "$change"
check 'show configured notes ref' -c core.notesRef=refs/notes/extra show --format='%N' "$empty"
check 'show notes shorthand' show --show-notes=refs/notes/extra --format='%N' "$change"
check 'log displayRef config' -c notes.displayRef=refs/notes/extra log --format='%N' -1 "$change"
GIT_NOTES_REF=refs/notes/extra check 'log env notes ref' log --format='%N' -1 "$empty"
check 'log no notes pretty' log --no-notes --format='%N' -1 "$empty"
check 'show annotated blob no note' show --format='%N' "$blob"
check 'format-patch invalid note ref' format-patch --stdout --notes=refs/notes/missing -1 "$change"
check 'log invalid note ref' log --notes=refs/notes/missing --format='%N' -1 "$change"
check 'log mboxrd empty message' log -1 --format=mboxrd "$empty_message"

# These summary formats are implemented by format-patch and match Git's
# diff body placement, including colored diffs.
check 'format-patch notes summary' format-patch --stdout --notes --color=always --summary -1 "$change"
check 'format-patch notes numstat' format-patch --stdout --notes --color=always --numstat -1 "$change"

check 'format-patch cover letter' format-patch --stdout --cover-letter -1 "$change"
check 'format-patch cover letter notes' format-patch --stdout --cover-letter --notes -2 "$change"

# Unsupported cases must fail explicitly instead of silently producing a
# plausible but incomplete mail: the cover letter's diffstat does not yet
# follow diff options, so ngit rejects them together.
run_ngit format-patch --stdout --cover-letter --stat -1 >"$out/unsupported.out" 2>"$out/unsupported.err"; rc=$?
if [ "$rc" -ne 0 ] && [ -s "$out/unsupported.err" ]; then pass=$((pass + 1))
else fail=$((fail + 1)); echo "FAIL unsupported format-patch --cover-letter --stat was not rejected"; fi

echo "history-silent-fixes: $pass passed, $fail failed"
[ "$fail" -eq 0 ]
