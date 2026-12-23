#!/bin/sh
# Compare diff's full-index option parsing and object-name output with Git.
# Usage: sh test/diff-full-index.sh
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d) || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$HOME" "$XDG_CONFIG_HOME" "$out/repo" "$out/outside" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit" repo="$out/repo" outside="$out/outside"
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "diff-full-index: $out is inside a repository; set TMPDIR elsewhere"; exit 1
fi
pass=0 fail=0
check() {
  label=$1; shift
  git "$@" > "$out/go" 2> "$out/ge"; gr=$?
  "$ngit" "$@" > "$out/no" 2> "$out/ne"; nr=$?
  if [ "$gr" = "$nr" ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then pass=$((pass + 1)); else
    fail=$((fail + 1)); echo "FAIL $label: $* (rc $gr/$nr)"
    diff "$out/go" "$out/no" | head -8; diff "$out/ge" "$out/ne" | head -6
  fi
}
git init -q -b main "$repo" || exit 1
cd "$repo" || exit 1
printf 'base\n' > tracked.txt; printf 'remove\n' > deleted.txt
printf 'delete in history\n' > tree-deleted.txt
printf 'old option path\n' > --full-index
git add -A && git commit -qm base || exit 1
printf 'second\n' > tracked.txt; rm tree-deleted.txt
printf 'new option path\n' > --full-index
printf 'tree add\n' > tree-add.txt
git add -A && git commit -qm second || exit 1
printf 'worktree\n' > tracked.txt; rm deleted.txt
printf 'modified after commit\n' > --full-index
printf 'staged addition\n' > staged.txt; git add staged.txt || exit 1
printf 'intent\n' > intent.txt; git add -N intent.txt || exit 1
printf 'left\n' > left.txt; printf 'right\n' > "$outside/right.txt"
for args in \
  'diff --full-index' 'diff --no-full-index' \
  'diff --full-index --no-full-index' 'diff --no-full-index --full-index' \
  'diff --full-index --abbrev=8' 'diff --abbrev=8 --full-index' \
  'diff --full-index --abbrev' 'diff --abbrev --full-index' \
  'diff --full-index --no-abbrev' 'diff --no-abbrev --full-index' \
  'diff --full-index --stat' 'diff --stat --full-index' \
  'diff --full-index --patch-with-stat' 'diff --patch-with-stat --full-index' \
  'diff --full-index --cached' 'diff --cached --full-index' \
  'diff --full-index --cached -- staged.txt' \
  'diff --full-index -- intent.txt' 'diff --full-index -- deleted.txt' \
  'diff --full-index HEAD~1 HEAD' 'diff --full-index HEAD~1 HEAD -- tree-deleted.txt tree-add.txt' \
  'diff --full-index -- --full-index'; do
  # Intentional word splitting passes options as individual Git arguments.
  # shellcheck disable=SC2086
  check "repo option $args" $args
done
check 'valid configured abbrev' -c core.abbrev=12 diff --full-index
check 'invalid configured abbrev' -c core.abbrev=abc diff --full-index
check 'configured abbrev restored after reset' -c core.abbrev=12 diff --full-index --no-full-index
check 'literal full-index path at default width' diff -- --full-index
check 'valid configured abbrev no-index' -c core.abbrev=12 diff --no-index --full-index left.txt "$outside/right.txt"
check 'invalid configured abbrev no-index' -c core.abbrev=abc diff --no-index --full-index left.txt "$outside/right.txt"
check 'full-index with value' diff --full-index=1
check 'no-full-index with value' diff --no-full-index=1
check 'in-repository no-index full' diff --no-index --full-index left.txt "$outside/right.txt"
check 'in-repository implicit no-index full' diff --full-index left.txt "$outside/right.txt"
check 'in-repository no-index reset' diff --no-index --full-index --no-full-index left.txt "$outside/right.txt"
check 'in-repository no-index abbrev order' diff --no-index --abbrev=8 --full-index left.txt "$outside/right.txt"
check 'in-repository no-index full value error' diff --no-index --full-index=x left.txt "$outside/right.txt"
check 'in-repository no-index no-full value error' diff --no-index --no-full-index=x left.txt "$outside/right.txt"
check 'in-repository implicit full value error' diff --full-index=1 left.txt "$outside/right.txt"
check 'in-repository implicit no-full value error' diff --no-full-index=1 left.txt "$outside/right.txt"
check 'in-repository explicit no-index usage' diff --no-index --full-index left.txt
cd "$outside" || exit 1
check 'outside invalid configured abbrev no-index' -c core.abbrev=abc diff --no-index --full-index right.txt /dev/null
check 'outside implicit no-index full' diff --full-index right.txt /dev/null
check 'outside implicit no-index reset' diff --full-index --no-full-index right.txt /dev/null
check 'outside explicit no-index full' diff --no-index --full-index right.txt /dev/null
check 'outside explicit full value error' diff --no-index --full-index=1 right.txt /dev/null
check 'outside explicit no-full value error' diff --no-index --no-full-index=1 right.txt /dev/null
check 'outside implicit full value error' diff --full-index=x right.txt /dev/null
check 'outside implicit no-full value error' diff --no-full-index=x right.txt /dev/null
check 'outside implicit no-index usage' diff --full-index right.txt

# Run both settings in one interpreter to prove command-local state resets.
python3 - "$root" "$repo" "$out" <<'PY'
import json
import os
from pathlib import Path
import subprocess
import sys

root, repo, out = Path(sys.argv[1]), Path(sys.argv[2]), Path(sys.argv[3])
source = (root / "lisp/ngit-main.el").read_text()
source = source.replace(
    '(file-name-directory (or load-file-name buffer-file-name))',
    json.dumps(str(root / "lisp") + "/"))
old = '(unless ngit-main--building-image'
new = '(ngit-main--load ' + json.dumps(str(root / "lisp") + "/") + ''' nil)
(let ((ngit--out nil) first second)
  (setq first (ngit-main '("diff" "--full-index" "--exit-code")))
  (ngit--flush)
  (princ "NGIT-FULL-INDEX-SPLIT")
  (setq second (ngit-main '("diff" "--exit-code")))
  (ngit--flush)
  (princ (format "NGIT-FULL-INDEX-STATUS:%d,%d" first second))
  (kill-emacs 0))'''
head, marker, tail = source.partition(old)
assert marker and tail
driver = out / "ngit-full-index-same-process.el"
driver.write_text(head + new)
env = os.environ.copy()
candidate = subprocess.run([env.get("NGIT_NELISP", "nelisp"), "--load", str(driver)], cwd=repo,
                           env=env, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
marker = b"NGIT-FULL-INDEX-SPLIT"
status_marker = b"NGIT-FULL-INDEX-STATUS:"
assert candidate.returncode == 0, (candidate.returncode, candidate.stderr)
assert candidate.stdout.count(marker) == candidate.stdout.count(status_marker) == 1
first, rest = candidate.stdout.split(marker)
second, statuses = rest.split(status_marker)
git_full = subprocess.run(["git", "diff", "--full-index", "--exit-code"], cwd=repo,
                          env=env, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
git_abbrev = subprocess.run(["git", "diff", "--exit-code"], cwd=repo,
                            env=env, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
expected_statuses = f"{git_full.returncode},{git_abbrev.returncode}".encode()
assert first == git_full.stdout and second == git_abbrev.stdout
assert candidate.stderr == git_full.stderr + git_abbrev.stderr
assert statuses == expected_statuses
print("same-process full-index then default: PASS")
PY
if [ "$?" -eq 0 ]; then pass=$((pass + 1)); else fail=$((fail + 1)); fi

conflict="$out/conflict"; git init -q -b main "$conflict" || exit 1
base=$(printf 'base\n' | git -C "$conflict" hash-object -w --stdin) || exit 1
ours=$(printf 'ours\n' | git -C "$conflict" hash-object -w --stdin) || exit 1
theirs=$(printf 'theirs\n' | git -C "$conflict" hash-object -w --stdin) || exit 1
printf 'resolved\n' > "$conflict/conflict.txt"
printf '100644 %s 1\tconflict.txt\n100644 %s 2\tconflict.txt\n100644 %s 3\tconflict.txt\n' "$base" "$ours" "$theirs" | git -C "$conflict" update-index --index-info || exit 1
cd "$conflict" || exit 1
check 'unmerged working-tree full-index' diff --full-index -- conflict.txt
echo "diff-full-index: $pass passed, $fail failed"
[ "$fail" -eq 0 ]
