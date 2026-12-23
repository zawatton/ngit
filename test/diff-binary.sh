#!/bin/sh
# Compare diff --binary option behavior and emitted patches with Git.
# Usage: TMPDIR=/outside/repository sh test/diff-binary.sh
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
  echo "diff-binary: $out is inside a repository; set TMPDIR elsewhere"; exit 1
fi
pass=0 fail=0
check() {
  label=$1; shift
  git "$@" > "$out/go" 2> "$out/ge"; gr=$?
  "$ngit" "$@" > "$out/no" 2> "$out/ne"; nr=$?
  same=1
  if [ "$gr" = "$nr" ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then pass=$((pass + 1)); else
    same=0
    fail=$((fail + 1)); echo "FAIL $label: $* (rc $gr/$nr)"
    diff "$out/go" "$out/no" | head -8; diff "$out/ge" "$out/ne" | head -6
  fi
  if [ "$same" -eq 1 ]; then
    sed -n '/^diff --git /,$p' "$out/no" > "$out/check.patch"
    if grep -q '^diff --git ' "$out/check.patch"; then
      case "$label" in
        'no-index in repository')
          if git -C "$repo" apply --check -p2 --directory=old "$out/check.patch" >/dev/null 2>&1; then pass=$((pass + 1)); else fail=$((fail + 1)); echo "FAIL $label: extracted no-index patch rejected by git apply --check"; fi
          ;;
        'implicit no-index in repository')
          strip=$(( $(printf '%s' "$repo" | awk -F/ '{print NF-1}') + 2 ))
          if git -C "$repo" apply --check "-p$strip" --directory=old "$out/check.patch" >/dev/null 2>&1; then pass=$((pass + 1)); else fail=$((fail + 1)); echo "FAIL $label: extracted no-index patch rejected by git apply --check -p$strip"; fi
          ;;
        *'outside repository'*)
          if git -C "$outside" apply --check -p2 --directory=old "$out/check.patch" >/dev/null 2>&1; then pass=$((pass + 1)); else fail=$((fail + 1)); echo "FAIL $label: extracted no-index patch rejected by git apply --check"; fi
          ;;
        *)
          base=HEAD
          case " $* " in
            *' HEAD~1 HEAD '*) base=HEAD~1 ;;
            *' HEAD~2 HEAD '*) base=HEAD~2 ;;
            *' HEAD~4 HEAD~3 '*) base=HEAD~4 ;;
          esac
          case " $* " in
            *' --cached '*)
              rm -f "$out/check.index" "$out/check.index.lock"
              if GIT_INDEX_FILE="$out/check.index" git -C "$repo" read-tree "$base" >/dev/null 2>&1 && GIT_INDEX_FILE="$out/check.index" git -C "$repo" apply --cached --check "$out/check.patch" >/dev/null 2>&1; then pass=$((pass + 1)); else fail=$((fail + 1)); echo "FAIL $label: extracted patch rejected by git apply --cached --check at $base"; fi
              ;;
            *' HEAD~'* )
              rm -f "$out/check.index" "$out/check.index.lock"
              if GIT_INDEX_FILE="$out/check.index" git -C "$repo" read-tree "$base" >/dev/null 2>&1 && GIT_INDEX_FILE="$out/check.index" git -C "$repo" apply --cached --check "$out/check.patch" >/dev/null 2>&1; then pass=$((pass + 1)); else fail=$((fail + 1)); echo "FAIL $label: extracted patch rejected by git apply --cached --check at $base"; fi
              ;;
            *)
              if git -C "$repo" apply --cached --check "$out/check.patch" >/dev/null 2>&1; then pass=$((pass + 1)); else fail=$((fail + 1)); echo "FAIL $label: extracted worktree patch rejected by git apply --cached --check"; fi
              ;;
          esac
          ;;
      esac
    fi
  fi
}
git init -q -b main "$repo" || exit 1
cd "$repo" || exit 1
printf 'base text\n' > text.txt
printf 'base\000binary\377\n' > binary.dat
printf 'old mode\n' > mode.txt
: > empty.txt
printf 'rename payload\000\001\002\n' > rename-old.bin
printf 'old binary\000\377\n' > type-change.dat
git add -A && git commit -qm base || exit 1
cp -p binary.dat "$out/base-binary"
printf 'changed text\n' > text.txt
printf 'changed\000binary\376\n' > binary.dat
chmod +x mode.txt
printf 'new binary\000\001\377\n' > added.bin
rm empty.txt
mv rename-old.bin rename-new.bin
printf 'new text\n' > type-change.txt
printf 'now text\n' > type-change.dat
git add -A || exit 1
git commit -qm second || exit 1
# Worktree-only changes and a staged change give ordinary and cached patches distinct preimages.
printf 'worktree text\n' > text.txt
printf 'worktree\000binary\375\n' > binary.dat
printf 'staged\000binary\374\n' > added.bin
git add added.bin || exit 1
for args in \
  'diff --binary' 'diff --binary --stat' 'diff --stat --binary' \
  'diff --binary --name-only' 'diff --name-only --binary' \
  'diff --binary --name-status' 'diff --name-status --binary' \
  'diff --binary --numstat' 'diff --numstat --binary' \
  'diff --binary --shortstat' 'diff --shortstat --binary' \
  'diff --binary --summary' 'diff --summary --binary' \
  'diff --binary --quiet' 'diff --quiet --binary' \
  'diff --binary --exit-code' 'diff --exit-code --binary' \
  'diff --binary -s' 'diff -s --binary' \
  'diff --binary --no-patch' 'diff --no-patch --binary' \
  'diff --no-patch --binary --stat' 'diff --binary --stat --no-patch' \
  'diff --binary --full-index' 'diff --full-index --binary' \
  'diff --binary --no-full-index' 'diff --no-full-index --binary' \
  'diff --binary --abbrev=8' 'diff --abbrev=8 --binary' \
  'diff --binary --cached' 'diff --cached --binary' \
  'diff --binary --cached -- added.bin' \
  'diff --binary HEAD~1 HEAD' 'diff HEAD~1 HEAD --binary' \
  'diff --binary HEAD~1 HEAD -- binary.dat added.bin' \
  'diff --binary -- text.txt binary.dat added.bin' \
  'diff --binary --no-binary' 'diff --no-binary --binary'; do
  # Intentional word splitting passes options as individual Git arguments.
  # shellcheck disable=SC2086
  check "option order $args" $args
done
for args in 'diff --binary=1' 'diff --no-binary=1' 'diff --no-binary=x'; do
  # shellcheck disable=SC2086
  check "option value error $args" $args
done
check 'configured abbrev' -c core.abbrev=12 diff --binary --full-index
check 'configured abbrev with explicit abbreviation' -c core.abbrev=12 diff --binary --abbrev=8
check 'invalid configured abbrev' -c core.abbrev=abc diff --binary
printf 'attr.dat binary\nattr-nodiff.dat -diff\nattr-driver.dat diff=text\nempty-binary.dat binary\n' > .gitattributes
git add .gitattributes && git commit -qm attributes || exit 1
printf 'changed binary attribute payload\n' > attr.dat
printf 'changed no-diff attribute payload\n' > attr-nodiff.dat
printf 'changed\000driver\n' > attr-driver.dat
git add attr.dat attr-nodiff.dat attr-driver.dat || exit 1
check 'binary attribute' diff --binary --cached -- attr.dat
check 'no-diff attribute' diff --binary --cached -- attr-nodiff.dat
check 'diff driver attribute' diff --binary --cached -- attr-driver.dat
: > empty-binary.dat
git add empty-binary.dat && git commit -qm empty-binary || exit 1
rm empty-binary.dat
git add -u empty-binary.dat || exit 1
check 'binary attribute empty-file deletion' diff --binary --cached --no-renames
python3 - "$out" <<'PY'
from pathlib import Path
import sys
p = Path(sys.argv[1])
(p / "boundary-base").write_bytes(b"a" * 8000)
(p / "boundary-8000").write_bytes(b"a" * 7999 + b"\0")
(p / "boundary-8001").write_bytes(b"a" * 8000 + b"\0")
import random
rng = random.Random(47)
data = bytes(rng.randrange(256) for _ in range(140000))
(p / "large-base").write_bytes(b"\0" + data)
changed = bytearray(data)
changed[70000] ^= 1
(p / "large-change").write_bytes(b"\0" + changed)
PY
cp "$out/boundary-base" boundary.bin
cp "$out/large-base" large.bin
git add boundary.bin large.bin && git commit -qm large-base || exit 1
cp "$out/boundary-8000" boundary.bin
check 'NUL boundary at 8000' diff --binary -- boundary.bin
cp "$out/boundary-8001" boundary.bin
check 'NUL boundary at 8001' diff --binary -- boundary.bin
cp "$out/large-change" large.bin
check 'large similar binary delta' diff --binary -- large.bin
git diff --binary -- large.bin > "$out/delta.patch"
if grep -q '^delta ' "$out/delta.patch"; then pass=$((pass + 1)); else fail=$((fail + 1)); echo 'FAIL large similar binary delta: expected delta body'; fi
printf 'totally different\000payload\377\n' > large.bin
check 'binary literal fallback' diff --binary -- large.bin
git diff --binary -- large.bin > "$out/literal.patch"
if grep -q '^literal ' "$out/literal.patch"; then pass=$((pass + 1)); else fail=$((fail + 1)); echo 'FAIL binary literal fallback: expected literal body'; fi
check 'tree summary with rename and mode changes' diff --binary --summary HEAD~4 HEAD~3
check 'rename detection' -c diff.renames=true diff --binary HEAD~4 HEAD~3
check 'rename disabled by config' -c diff.renames=false diff --binary HEAD~4 HEAD~3
check 'rename enabled by config' -c diff.renames=true diff --binary HEAD~4 HEAD~3
check 'rename explicit override' -c diff.renames=false diff --binary -M HEAD~4 HEAD~3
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
  (setq first (ngit-main '("diff" "--binary")))
  (ngit--flush)
  (princ "NGIT-BINARY-SPLIT")
  (setq second (ngit-main '("diff")))
  (ngit--flush)
  (princ (format "NGIT-BINARY-STATUS:%d,%d" first second))
  (kill-emacs 0))'''
head, marker, tail = source.partition(old)
assert marker and tail
driver = out / "ngit-binary-same-process.el"
driver.write_text(head + new)
env = os.environ.copy()
candidate = subprocess.run([env["NGIT_NELISP"], "--load", str(driver)], cwd=repo,
                           env=env, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
split_marker = b"NGIT-BINARY-SPLIT"
status_marker = b"NGIT-BINARY-STATUS:"
first_ref = subprocess.run(["git", "diff", "--binary"], cwd=repo, env=env,
                           stdout=subprocess.PIPE, stderr=subprocess.PIPE)
second_ref = subprocess.run(["git", "diff"], cwd=repo, env=env,
                            stdout=subprocess.PIPE, stderr=subprocess.PIPE)
try:
    first, rest = candidate.stdout.split(split_marker)
    second, statuses = rest.split(status_marker)
    expected = f"{first_ref.returncode},{second_ref.returncode}".encode()
    ok = (candidate.returncode == 0 and first == first_ref.stdout and second == second_ref.stdout
          and candidate.stderr == first_ref.stderr + second_ref.stderr and statuses == expected)
except ValueError:
    ok = False
if ok:
    print("same-process binary then default: PASS")
else:
    print("same-process binary then default: FAIL")
    print(f"candidate rc {candidate.returncode}; expected {first_ref.returncode}/{second_ref.returncode}")
    sys.exit(1)
PY
if [ "$?" -eq 0 ]; then pass=$((pass + 1)); else fail=$((fail + 1)); fi
mkdir -p old new "$outside/old" "$outside/new"
left="$repo/old/file.bin"; right="$repo/new/file.bin"
cp "$out/base-binary" "$left"; printf 'no-index\000changed\377\n' > "$right"
cp "$out/base-binary" "$outside/old/file.bin"
printf 'outside implicit\000changed\376\n' > "$outside/new/file.bin"
check 'no-index in repository' diff --no-index --binary old/file.bin new/file.bin
check 'implicit no-index in repository' diff --binary "$repo/old/file.bin" "$outside/new/file.bin"
check 'no-index no-binary error' diff --no-index --binary --no-binary old/file.bin new/file.bin
check 'no-index binary value error' diff --no-index --binary=1 old/file.bin new/file.bin
base=$(printf 'base\000binary\n' | git hash-object -w --stdin) || exit 1
ours=$(printf 'ours\000binary\n' | git hash-object -w --stdin) || exit 1
theirs=$(printf 'theirs\000binary\n' | git hash-object -w --stdin) || exit 1
printf 'resolved\000binary\n' > conflict.bin
printf '100644 %s 1\tconflict.bin\n100644 %s 2\tconflict.bin\n100644 %s 3\tconflict.bin\n' "$base" "$ours" "$theirs" | git update-index --index-info || exit 1
check 'unmerged binary conflict' diff --binary -- conflict.bin
cd "$outside" || exit 1
cp "$out/base-binary" old/file.bin; printf 'outside\000changed\377\n' > new/file.bin
check 'no-index outside repository' diff --no-index --binary old/file.bin new/file.bin
check 'implicit no-index outside repository' diff --binary old/file.bin new/file.bin
check 'outside no-index no-binary error' diff --no-index --binary --no-binary old/file.bin new/file.bin
check 'outside no-index binary value error' diff --no-index --binary=1 old/file.bin new/file.bin
echo "diff-binary: $pass passed, $fail failed"
[ "$fail" -eq 0 ]
