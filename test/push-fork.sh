#!/bin/sh
# A local push forks the waiting receive-pack: compare the hooks and results
# with git at the same path.
here=$(CDPATH= cd "$(dirname "$0")/.." && pwd) || exit 1
ngit=${NGIT:-$here/bin/ngit}
git=${GIT:-/usr/bin/git}
tmp=$(mktemp -d) || exit 1
export GIT_CONFIG_GLOBAL=/dev/null GIT_AUTHOR_NAME=a GIT_AUTHOR_EMAIL=a@b \
  GIT_COMMITTER_NAME=a GIT_COMMITTER_EMAIL=a@b \
  GIT_AUTHOR_DATE='1112911993 +0000' GIT_COMMITTER_DATE='1112911993 +0000'
pass=0 fail=0

check() {
  if [ "$2" = "$3" ]; then pass=$((pass + 1))
  else fail=$((fail + 1)); printf 'FAIL %s\n--- git\n%s\n--- ngit\n%s\n' "$1" "$2" "$3"; fi
}

run() { # TOOL: push cases in a fresh tree at the same path
  tool=$1
  [ ! -e "$tmp/w" ] || mv "$tmp/w" "$tmp/old-$2"
  mkdir -p "$tmp/w/a b" && cd "$tmp/w/a b" || exit 1
  "$git" init -q --bare 'r 日.git'
  "$git" init -q work && cd work && "$git" commit -q --allow-empty -m one
  "$git" -C "../r 日.git" config receive.advertisePushOptions true
  cat >"../r 日.git/hooks/pre-receive" <<'HOOK'
#!/bin/sh
cat
pwd
# Only git itself sets GIT_EXEC_PATH.
env | grep '^GIT_' | grep -v -e QUARANTINE -e OBJECT_DIR -e EXEC_PATH | sort
for f in /proc/$$/fd/*; do printf '%s ' "${f##*/}"; done; echo
echo err >&2
HOOK
  chmod +x "../r 日.git/hooks/pre-receive"
  "$tool" -c foo.bar=1 push "../r 日.git" HEAD:refs/heads/main 2>&1; echo "st $?"
  "$tool" push "../r 日.git" HEAD:refs/heads/main 2>&1; echo "st $?"
  "$tool" -C . push -o x "../r 日.git" HEAD:refs/heads/o 2>&1; echo "st $?"
  "$tool" push "../r 日.git" :main 2>&1; echo "st $?"
  "$tool" push "../missing" HEAD 2>&1; echo "st $?"
  raw=$(printf '../r\377.git'); "$git" init -q --bare "$raw"
  "$tool" push -q "$raw" HEAD:refs/heads/raw 2>&1; echo "st $?"
  "$git" -C "$raw" for-each-ref
  printf '#!/bin/sh\nexit 1\n' >"../r 日.git/hooks/pre-receive"
  "$tool" push "../r 日.git" HEAD:refs/heads/no 2>&1; echo "st $?"
  "$git" -C "../r 日.git" for-each-ref
}

git_out=$(run "$git" git </dev/null); ngit_out=$(run "$ngit" ngit </dev/null)
check push "$git_out" "$ngit_out"
[ -z "${VERBOSE-}" ] || printf "%s\n" "$ngit_out"
printf 'push-fork: %d passed, %d failed (%s)\n' "$pass" "$fail" "$tmp"
[ "$fail" = 0 ]
