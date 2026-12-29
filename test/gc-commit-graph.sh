#!/bin/sh
# Compare the graph lifecycle after object deletion and check that reachable reads stay valid.
# Usage: test/gc-commit-graph.sh monolithic|split [gc|prune|repack]
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
graph=${1:?commit-graph mode required}
operation=${2:-gc}
case $graph in monolithic|split) ;; *) exit 2 ;; esac
case $operation in gc|prune|repack) ;; *) exit 2 ;; esac
sh "$root/tools/build-elc.sh"
fx=${NGIT_FIXTURE_DIR:-${TMPDIR:-/tmp}/ngit-fixtures}
mkdir -p "$fx"
out=$(mktemp -d "$fx/.commit-graph-XXXXXXXX")
trap 'rm -rf "$out"' EXIT
export GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null GIT_OPTIONAL_LOCKS=0
export GIT_AUTHOR_NAME='Test Author' GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME='Test Author' GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE='1700600000 +0900' GIT_COMMITTER_DATE='1700600000 +0900'
repo=$out/repo
git init -q "$repo"
git -C "$repo" config gc.auto 0
git -C "$repo" config maintenance.auto false
git -C "$repo" config core.logAllRefUpdates true
echo base >"$repo/file"
git -C "$repo" add file
git -C "$repo" commit -qm base
base=$(git -C "$repo" rev-parse HEAD)
if [ "$graph" = split ]; then
  git -C "$repo" commit-graph write --reachable --split
fi
echo discarded >>"$repo/file"
git -C "$repo" commit -qam discarded
discarded=$(git -C "$repo" rev-parse HEAD)
if [ "$graph" = split ]; then
  git -C "$repo" commit-graph write --reachable --split=no-merge
  test "$(find "$repo/.git/objects/info/commit-graphs" -name 'graph-*.graph' | wc -l)" -eq 2
else
  git -C "$repo" commit-graph write --reachable
  test -s "$repo/.git/objects/info/commit-graph"
fi
git -C "$repo" fsck --full --strict --no-progress >"$out/before-fsck" 2>&1
# Packed objects exercise the deleting-repack path; prune needs loose objects.
if [ "$operation" != prune ]; then git -C "$repo" repack -adq; fi
git -C "$repo" reset -q --hard "$base"
git -C "$repo" reflog expire --expire=now --expire-unreachable=now --all
git -C "$repo" rev-list --objects --all | LC_ALL=C sort >"$out/before"
reference=$out/ref
cp -a "$repo" "$reference"

graph_files() {
  (cd "$1/.git/objects/info"
   for path in commit-graph commit-graphs/commit-graph-chain commit-graphs/graph-*.graph; do
     if [ -f "$path" ]; then sha256sum "$path"; fi
   done)
}

case $operation in
  gc) set -- gc --prune=now ;;
  prune)
    graph_files "$repo" >"$out/before-graph"
    test -s "$out/before-graph"
    "$root/bin/ngit" -C "$repo" prune --dry-run >"$out/dry"
    graph_files "$repo" >"$out/after-graph"
    cmp "$out/before-graph" "$out/after-graph"
    git -C "$repo" cat-file -e "$discarded"
    git -C "$repo" commit-graph verify
    set -- prune --expire=now ;;
  repack) set -- repack -a -d -q ;;
esac
git -C "$reference" "$@"
"$root/bin/ngit" -C "$repo" "$@"

if git -C "$repo" cat-file -e "$discarded" 2>/dev/null; then
  echo "FAIL: $graph $operation retained the unreachable commit"
  exit 1
fi
"$root/bin/ngit" -C "$repo" rev-list --objects --all | LC_ALL=C sort >"$out/after"
cmp "$out/before" "$out/after"
git -C "$repo" -c core.commitGraph=false fsck --full --strict --no-progress
graph_files "$reference" >"$out/ref-graph"
graph_files "$repo" >"$out/after-graph"
cmp "$out/ref-graph" "$out/after-graph"

# Standalone prune and repack retain the old graph. Verify must describe
# its missing commit, while a normal history walk must still succeed.
ref_status=0
ngit_status=0
git -C "$reference" commit-graph verify >"$out/ref-out" 2>"$out/ref-error" || ref_status=$?
"$root/bin/ngit" -C "$repo" commit-graph verify >"$out/ngit-out" 2>"$out/ngit-error" || ngit_status=$?
test "$ref_status" -eq "$ngit_status"
cmp "$out/ref-out" "$out/ngit-out"
cmp "$out/ref-error" "$out/ngit-error"
echo "PASS: $graph $operation matched Git's graph lifecycle and reachable history"
