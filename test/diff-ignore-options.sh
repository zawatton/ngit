#!/bin/sh
# Compare Git and ngit under -w, -b, --ignore-space-at-eol,
# --ignore-cr-at-eol, --ignore-blank-lines and -I on generated files with
# varied spaces, tabs, carriage returns and missing final newlines: patch,
# stat, numstat and shortstat output, plus show with a separate -I value.
# Usage: TMPDIR=/outside/repository sh test/diff-ignore-options.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d) || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$HOME" "$XDG_CONFIG_HOME" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit"
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "diff-ignore-options: $out is inside a repository; set TMPDIR elsewhere"
  exit 1
fi
pass=0 fail=0
check() { # check REPO ARGS...
  dir=$1; shift
  (cd "$dir" && git "$@") > "$out/go" 2> "$out/ge"; gr=$?
  (cd "$dir" && "$ngit" "$@") > "$out/no" 2> "$out/ne"; nr=$?
  if [ "$gr" = "$nr" ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL ($dir) $* (rc $gr/$nr)"
    diff "$out/go" "$out/no" | head -8
  fi
}
gen() { # gen DIR SEED COUNT: old files in DIR/a, new files in DIR/b
  python3 -I - "$@" <<'PY'
import random, sys, os
d, seed, count = sys.argv[1], int(sys.argv[2]), int(sys.argv[3]); random.seed(seed)
for s in 'ab': os.makedirs(os.path.join(d, s), exist_ok=True)
words=['foo','bar','x = 1;','if (a)','return b;','}','{','// note','#define Y','']
def ws(): return random.choice(['',' ','  ','\t',' \t'])
def vary(w):
    r=random.random()
    if not w: return random.choice(['','',' ','\t','\r'])
    if r<0.5: return w
    if r<0.65: return ws()+w
    if r<0.8: return w+ws()
    if r<0.9: return w.replace(' ',random.choice(['  ','\t','']),1)
    return w+'\r'
for k in range(count):
    base=[random.choice(words) for _ in range(random.randint(0,30))]
    a=[vary(w) for w in base]; b=[vary(w) for w in base]
    for _ in range(random.randint(0,3)):
        p=random.randint(0,len(b))
        if random.random()<0.5: b[p:p]=[vary(random.choice(words)) for _ in range(random.randint(1,3))]
        elif b: del b[p:p+random.randint(1,2)]
    for side,lines in (('a',a),('b',b)):
        t='\n'.join(lines)+('\n' if lines and random.random()<0.9 else '')
        open(os.path.join(d,side,'w%03d.c'%k),'w').write(t)
PY
}
for seed in 11 13; do
  src="$out/src$seed" repo="$out/r$seed"
  gen "$src" "$seed" 150 || exit 1
  git init -q "$repo" && cp "$src"/a/* "$repo"/ && (cd "$repo" && git add -A && git commit -qm old) || exit 1
  (cd "$repo" && git rm -q -- *.c) && cp "$src"/b/* "$repo"/ && (cd "$repo" && git add -A && git commit -qm new) || exit 1
  for opts in '-w' '-b' '--ignore-space-at-eol' '--ignore-cr-at-eol' '--ignore-blank-lines' \
    '-w --ignore-blank-lines' '-I foo' '-I ^#' '-I ^$' '-w -I note' '-b -W' '-w --stat' \
    '-I foo --numstat' '-I foo --stat' '-b --shortstat' '-I foo -U1 --inter-hunk-context=3'; do
    # shellcheck disable=SC2086
    check "$repo" diff $opts HEAD~ HEAD
  done
  check "$repo" show -I foo --stat
  check "$repo" show --ignore-matching-lines foo
  check "$repo" log -p -1 -I foo
  check "$repo" format-patch --stdout -I foo -1
  for opts in '--exit-code -I foo' '--quiet -I foo' '--exit-code -w' '--quiet --ignore-blank-lines'; do
    # shellcheck disable=SC2086
    check "$repo" diff $opts HEAD~ HEAD
  done
  for opts in '-w' '-I foo --stat' '-I foo --numstat' '--ignore-blank-lines --stat'; do
    # shellcheck disable=SC2086
    check "$src" diff --no-index $opts a b
  done
done
# xdl_blankline: without whitespace options a record of at most one byte
# is blank, so a final one-character line without newline is ignorable.
bl="$out/bl"
git init -q "$bl" || exit 1
printf '\tstmt 895;\n\tstmt 572;\n}\n}' > "$bl/f.c"
printf 'a\nb\nc\nd\ne\nf\ng\nz' > "$bl/g.c"
(cd "$bl" && git add -A && git commit -qm old) || exit 1
printf '\tstmt 895;\n\tstmt 572;\n\n}\n}\n' > "$bl/f.c"
printf 'a\nB\nc\nd\ne\nf\ng\n' > "$bl/g.c"
(cd "$bl" && git commit -qam new) || exit 1
for opts in '--ignore-blank-lines' '-U1 --inter-hunk-context=2 --ignore-blank-lines' \
  '-U1 --ignore-blank-lines' '--ignore-blank-lines --numstat' '-w --ignore-blank-lines' \
  '--exit-code --ignore-blank-lines' '--quiet --ignore-blank-lines'; do
  # shellcheck disable=SC2086
  check "$bl" diff $opts HEAD~ HEAD
done
echo "diff-ignore-options: $pass passed, $fail failed"
[ "$fail" = 0 ]
