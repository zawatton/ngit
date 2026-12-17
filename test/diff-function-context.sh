#!/bin/sh
# Compare Git and ngit -W (--function-context) and --inter-hunk-context
# output on generated C-like files: function lines (def_ff: a leading
# letter, '_' or '$'), blank and whitespace-only lines, missing final
# newlines, appends and deletions near the ends of the file.
# Usage: TMPDIR=/outside/repository sh test/diff-function-context.sh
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
  echo "diff-function-context: $out is inside a repository; set TMPDIR elsewhere"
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
import os, random, sys
d, seed, count = sys.argv[1], int(sys.argv[2]), int(sys.argv[3])
random.seed(seed)
for side in 'ab':
    os.makedirs(os.path.join(d, side), exist_ok=True)
def line():
    r = random.random()
    if r < 0.18: return 'func_%d() {' % random.randint(0, 99)
    if r < 0.30: return ''
    if r < 0.35: return '   '
    if r < 0.40: return '}'
    return '\tstmt %d;' % random.randint(0, 999)
for k in range(count):
    a = [line() for _ in range(random.randint(0, 40))]
    b = list(a)
    for _ in range(random.randint(1, 4)):
        op, p = random.random(), random.randint(0, len(b))
        if op < 0.4 and b: b[min(p, len(b) - 1)] = '\tchanged %d;' % random.randint(0, 999)
        elif op < 0.7: b[p:p] = [line() for _ in range(random.randint(1, 3))]
        elif b: del b[p:p + random.randint(1, 3)]
    for side, lines in (('a', a), ('b', b)):
        text = '\n'.join(lines) + ('\n' if lines and random.random() < 0.9 else '')
        with open(os.path.join(d, side, 'f%03d.c' % k), 'w') as f:
            f.write(text)
PY
}
for seed in 1 5; do
  src="$out/src$seed" repo="$out/r$seed"
  gen "$src" "$seed" 150 || exit 1
  git init -q "$repo" && cp "$src"/a/* "$repo"/ && (cd "$repo" && git add -A && git commit -qm old) || exit 1
  (cd "$repo" && git rm -q -- *.c) && cp "$src"/b/* "$repo"/ && (cd "$repo" && git add -A && git commit -qm new) || exit 1
  for opts in '-W' '-W -U0' '-W -U1' '-W --inter-hunk-context=4' '-W --ignore-blank-lines' \
    '-W -U1 --ignore-blank-lines' '-W -w' '-W --histogram' '-U2 --inter-hunk-context=5' \
    '-U1 --inter-hunk-context=2'; do
    # shellcheck disable=SC2086
    check "$repo" diff $opts HEAD~ HEAD
  done
  check "$repo" log -p -W -1
  check "$repo" show -W -U1
  check "$repo" format-patch --stdout -W -U0 -1
  check "$repo" -c diff.context=1 format-patch --stdout -W -1
  check "$repo" format-patch --stdout -W --unified=5 -1
  check "$out" diff --no-index -W "$src/a" "$src/b"
done
echo "diff-function-context: $pass passed, $fail failed"
[ "$fail" = 0 ]
