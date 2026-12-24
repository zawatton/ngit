#!/bin/sh
# --recurse-submodules: run each case with git and ngit at the same path and
# compare output, status and repository state.
# Usage: sh test/submodule-recurse.sh [ngit] [scratch]
here=$(cd "$(dirname "$0")/.." && pwd)
NGIT=${1:-$here/bin/ngit}
W=${2:-$(mktemp -d)}
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$W/gitconfig" \
  GIT_AUTHOR_NAME=a GIT_AUTHOR_EMAIL=a@x GIT_COMMITTER_NAME=a GIT_COMMITTER_EMAIL=a@x \
  GIT_AUTHOR_DATE='1700000000 +0000' GIT_COMMITTER_DATE='1700000000 +0000'
mkdir -p "$W"
printf '[protocol "file"]\n\tallow = always\n[init]\n\tdefaultBranch = main\n' >"$W/gitconfig"
G=/usr/bin/git
pass=0 fail=0

# Superproject history: c0 (no submodule), c1 (sm with nested in), c2 (sm moved
# forward), c3 (sm removed, a file in its place).
fixture() {
  rm -rf "$W/fix"; mkdir -p "$W/fix" "$W/r"; cd "$W/fix" || exit 1
  $G init -q inner; (cd inner; echo i1 >i; $G add i; $G commit -qm i1)
  $G init -q sub; (cd sub; echo 1 >f; $G add f; $G commit -qm s1; $G submodule add -q ../inner in; $G commit -qm s1b)
  $G init -q super; cd super || exit 1
  echo top >t; $G add t; $G commit -qm c0; $G tag c0
  $G submodule add -q ../sub 'sm' ; $G submodule update -q --init --recursive; $G commit -qm c1; $G tag c1
  (cd sm; echo 2 >f; echo g >g; $G add f g; $G commit -qm s2; cd in; $G checkout -q main; echo i2 >i; $G commit -qam i2)
  (cd sm; $G add in; $G commit -qm s3); $G add sm; $G commit -qm c2; $G tag c2
  $G checkout -q -b gone; $G rm -qr sm 2>/dev/null; echo file >sm; $G add sm; $G commit -qm c3; $G tag c3
  $G checkout -q main; $G submodule update -q --init --recursive
}

state() {
  $G status --porcelain=v1 --ignore-submodules=none
  $G ls-files -s; $G symbolic-ref -q HEAD; $G rev-parse HEAD
  find . -name .git -prune -o -print | sort | while read -r f; do
    if [ -f "$f" ]; then printf '%s %s\n' "$f" "$(cksum <"$f")"; else echo "$f"; fi
  done
  find .git/modules .git/worktrees -name HEAD ! -path '*/logs/*' 2>/dev/null | sort | while read -r head; do
    d=${head%/HEAD}; echo "== $d"; [ -f "$d/config" ] && cat "$d/config"; $G --git-dir="$d" rev-parse HEAD; $G --git-dir="$d" ls-files -s
  done
  find . -name .git -type f | sort | while read -r f; do echo "== $f"; head -n 5 "$f"; done
}

# case NAME SETUP ARGS...
tc() {
  name=$1 setup=$2; shift 2
  for side in git ngit; do
    rm -rf "$W/r"; mkdir -p "$W/r"; cp -a "$W/${FIX:-fix}/." "$W/r/"
    cd "$W/r/super" || exit 1
    # The copy changed inodes; neither program refreshes a submodule first.
    for d in . sm sm/in "${SM:-.}"; do $G -C "$d" update-index -q --refresh 2>/dev/null; done
    eval "$setup" >/dev/null 2>&1
    if [ $side = git ]; then $G "$@" >"$W/out" 2>&1; else "$NGIT" "$@" >"$W/out" 2>&1; fi </dev/null
    echo "status $?" >>"$W/out"
    state >>"$W/out" 2>&1
    [ -d ../wt ] && (cd ../wt && state) >>"$W/out" 2>&1
    mv "$W/out" "$W/$side.out"
  done
  if cmp -s "$W/git.out" "$W/ngit.out"; then pass=$((pass+1)); else
    fail=$((fail+1)); echo "FAIL $name"; diff "$W/git.out" "$W/ngit.out" | head -${SHOW:-8}; fi
}

. "$here/test/submodule-recurse.cases"

# Embedded git directories, names with blanks and Japanese, a linked work tree.
embed() { # a submodule 'sub' with a nested 'in', both with their own .git
  rm -rf "$W/fix2"; mkdir -p "$W/fix2/super"; cd "$W/fix2/super" || exit 1
  $G init -q; echo f >f; $G add f; $G commit -qm 0; $G branch b
  $G init -q sub
  (cd sub; echo s >s; $G add s; $G commit -qm s; $G init -q in; cd in; echo i >i; $G add i; $G commit -qm i; cd ..
   printf '[submodule "in"]\n\tpath = in\n\turl = ../in\n' >.gitmodules; $G add .gitmodules in; $G commit -qm in; $G config submodule.in.url x)
  printf '[submodule "sub"]\n\tpath = sub\n\turl = ../sub\n' >.gitmodules; $G add .gitmodules sub; $G config submodule.sub.url x; $G commit -qm sub
  $G checkout -q b; mv sub ../keep; echo F >sub; $G add sub; $G commit -qm file; rm sub; $G checkout -q main; rmdir sub 2>/dev/null; mv ../keep sub
}
embed >/dev/null 2>&1
# ngit refuses to replace a submodule holding work: nothing may change.
keep() { # NAME SETUP ARGS...
  name=$1 setup=$2; shift 2
  rm -rf "$W/r"; mkdir -p "$W/r"; cp -a "$W/fix2/." "$W/r/"; cd "$W/r/super" || exit 1
  for d in . sub sub/in; do $G -C $d update-index -q --refresh; done
  eval "$setup"; before=$(state 2>&1)
  "$NGIT" "$@" >"$W/out" 2>&1 </dev/null; st=$?
  if [ $st != 0 ] && grep -q 'untracked or modified' "$W/out" && [ "$before" = "$(state 2>&1)" ] && [ -d sub/in/.git ]; then
    pass=$((pass+1)); else fail=$((fail+1)); echo "FAIL $name ($st)"; head -5 "$W/out"; fi
}
keep file-untracked 'echo p >sub/new' checkout $R b
keep file-modified 'echo p >sub/s' reset $R --keep b
keep file-nested-untracked 'echo p >sub/in/new' switch $R b
keep file-nested-modified 'echo p >sub/in/i' checkout $R b
keep file-restore 'echo p >sub/new' restore $R --source=b sub
# With nothing to lose, or when forced, the file takes over and the git
# directories are kept (git deletes them).
moved() { # NAME SETUP ARGS...
  name=$1 setup=$2; shift 2
  rm -rf "$W/r"; mkdir -p "$W/r"; cp -a "$W/fix2/." "$W/r/"; cd "$W/r/super" || exit 1
  for d in . sub sub/in; do $G -C $d update-index -q --refresh; done
  eval "$setup"
  "$NGIT" "$@" >"$W/out" 2>&1 </dev/null; st=$?
  if [ $st = 0 ] && [ -f sub ] && $G --git-dir=.git/modules/sub --work-tree=. log -1 --oneline >/dev/null 2>&1 &&
    $G --git-dir=.git/modules/sub/modules/in --work-tree=. log -1 --oneline >/dev/null 2>&1 && grep -q "'sub/in'" "$W/out"; then
    pass=$((pass+1)); else fail=$((fail+1)); echo "FAIL $name ($st)"; head -5 "$W/out"; fi
}
moved file-clean ':' checkout $R b
moved file-force 'echo p >sub/new' checkout -f $R b
moved file-hard 'echo p >sub/in/i' reset $R --hard b

FIX=fix2 SM=sub
tc embedded-remove "$G checkout -q -b n; $G rm -q --cached sub .gitmodules; $G commit -qm n; $G checkout -q main" checkout $R n
tc embedded-bad-name "printf '[submodule \"../x\"]\n\tpath = sub\n\turl = ../sub\n' >.gitmodules; $G config 'submodule.../x.url' x; $G commit -qam bad" checkout $R b
FIX= SM=
tc sym-parent "$G checkout -q -b l; mkdir d; $G mv sm d/sm; $G commit -qm d; $G checkout -q main; $G submodule update -q; rm -rf d; ln -s /nonexistent d" checkout $R l
tc subdir "$C1; mkdir dd" -C dd checkout $R c2
tc worktree "$G worktree add -q ../wt c1; $G -C ../wt submodule update -q --init --recursive" -C ../wt checkout $R c2
tc worktree-reset "$G worktree add -q ../wt c2; $G -C ../wt submodule update -q --init --recursive" -C ../wt reset $R --hard c0

names() { # submodule names and paths with blanks, quotes and Japanese
  rm -rf "$W/fix3"; mkdir -p "$W/fix3"; cd "$W/fix3" || exit 1
  $G init -q lib; (cd lib; echo 1 >f; $G add f; $G commit -qm 1; echo 2 >f; $G commit -qam 2)
  $G init -q super; cd super || exit 1; echo t >t; $G add t; $G commit -qm 0; $G tag c0
  $G submodule add -q ../lib "日本 'x' sm"; (cd "日本 'x' sm"; $G checkout -q HEAD~1); $G add .; $G commit -qm 1; $G tag c1
  (cd "日本 'x' sm"; $G checkout -q main); $G commit -qam 2; $G tag c2
}
names >/dev/null 2>&1
FIX=fix3 SM="日本 'x' sm"
tc jp-back ':' checkout $R c1
tc jp-remove ':' reset $R --hard c0
tc jp-create "$G checkout -q $R c0" checkout $R c2
FIX= SM=
echo "passed $pass failed $fail"
[ $fail = 0 ]
