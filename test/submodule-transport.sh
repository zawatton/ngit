#!/bin/sh
# fetch, pull and push with --recurse-submodules: run each case with git and
# ngit at the same path and compare output, status, refs and FETCH_HEAD of
# every repository.
# Usage: sh test/submodule-transport.sh [ngit] [scratch] [case-name-pattern]
here=$(cd "$(dirname "$0")/.." && pwd)
NGIT=${1:-$here/bin/ngit}
W=${2:-$(mktemp -d)}
ONLY=${3:-*}
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$W/gitconfig" \
  GIT_AUTHOR_NAME=a GIT_AUTHOR_EMAIL=a@x GIT_COMMITTER_NAME=a GIT_COMMITTER_EMAIL=a@x \
  GIT_AUTHOR_DATE='1700000000 +0000' GIT_COMMITTER_DATE='1700000000 +0000'
mkdir -p "$W/old"
printf '[protocol "file"]\n\tallow = always\n[init]\n\tdefaultBranch = main\n' >"$W/gitconfig"
G=/usr/bin/git
pass=0 fail=0

# Keep what was there before out of the way instead of deleting it.
away() { [ -e "$1" ] && mv "$1" "$(mktemp -d "$W/old/XXXXXX")/"; }

# The servers inner, sub (with in) and super (with sm and a second submodule
# whose name is $2), and a clone 'work' of super.  $1 names the fixture.
base() {
  away "$W/$1"; mkdir -p "$W/$1"; cd "$W/$1" || exit 1
  $G init -q inner; (cd inner; echo i1 >i; $G add i; $G commit -qm i1)
  $G init -q sub; (cd sub; echo 1 >f; $G add f; $G commit -qm s1; $G submodule add -q ../inner in; $G commit -qm s1b)
  $G init -q super; (cd super; echo t >t; $G add t; $G commit -qm c0; $G submodule add -q ../sub sm
    $G submodule add -q ../sub "$2"; $G submodule update -q --init --recursive; $G commit -qm c1)
  for r in inner sub super; do $G -C $r config receive.denyCurrentBranch ignore; done
  $G clone -q --recurse-submodules super work
}
# The servers move on: sm points at a new commit of sub, which moves in.
advance() {
  (cd inner; echo i2 >i; $G commit -qam i2)
  (cd sub; (cd in; $G fetch -q; $G checkout -q origin/main); echo 2 >f; $G add f in; $G commit -qm s2)
  (cd super; (cd sm; $G fetch -q; $G checkout -q origin/main); $G add sm; $G commit -qm c2)
}
# The clone moves on: new commits in sm/in, sm and the superproject.
local_commits() {
  cd work || exit 1
  (cd sm/in; $G checkout -q main; echo n >n; $G add n; $G commit -qm n)
  (cd sm; $G checkout -q main; echo m >m; $G add m in; $G commit -qm m)
  $G add sm; $G commit -qm sup
}

state() {
  find . -name FETCH_HEAD | sort | while read -r f; do echo "== $f"; cat "$f"; done
  find . -name HEAD ! -path '*/logs/*' -path '*.git*' | sort | while read -r h; do
    d=${h%/HEAD}; echo "== $d"; $G --git-dir="$d" --work-tree="$d" for-each-ref
  done
}

# tc NAME FIXTURE SETUP ARGS...   (SETUP and the command run in work/)
tc() {
  name=$1 fix=$2 setup=$3; shift 3
  case $name in $ONLY) ;; *) return ;; esac
  for side in git ngit; do
    away "$W/r"; mkdir -p "$W/r"; cp -a "$W/$fix/." "$W/r/"
    # The URLs of the clones are absolute: point them at the copy.
    find "$W/r" -name config -path '*work/.git*' -exec sed -i "s#$W/$fix/#$W/r/#g" {} +
    cd "$W/r/work" || exit 1
    eval "$setup" >/dev/null 2>&1
    if [ $side = git ]; then prog=$G; else prog=$NGIT; fi
    case $name in
      # merge's "Updating" line is buffered differently: compare each stream.
      *-staged) timeout 60 "$prog" "$@" >"$W/out" 2>"$W/err" </dev/null; status=$?; cat "$W/err" >>"$W/out" ;;
      *) timeout 60 "$prog" "$@" >"$W/out" 2>&1 </dev/null; status=$? ;;
    esac
    echo "status $status" >>"$W/out"
    (cd "$W/r" && state) >>"$W/out" 2>&1
    case $name in l-*|n-pull*|w-pull|c-pull|x-protocol-pull) $G status --porcelain >>"$W/out" 2>&1; $G submodule status --recursive >>"$W/out" 2>&1 ;; esac
    mv "$W/out" "$W/$side.out"
  done
  if cmp -s "$W/git.out" "$W/ngit.out"; then pass=$((pass+1)); else
    fail=$((fail+1)); echo "FAIL $name"; diff "$W/git.out" "$W/ngit.out" | head -${SHOW:-10}; fi
}

{ base f sm2; advance; } >/dev/null 2>&1
{ base p sm2; local_commits; } >/dev/null 2>&1
{ base j 'sub 日本'; advance; } >/dev/null 2>&1
# A recorded commit that only a ref outside refs/heads holds.
{ base o sm2
  (cd sub; echo o >o; $G add o; $G commit -qm orphan; $G update-ref refs/other/o HEAD; $G reset -q --hard HEAD^)
  (cd super/sm; $G fetch -q origin refs/other/o; $G checkout -q FETCH_HEAD); (cd super; $G add sm; $G commit -qm orphan)
} >/dev/null 2>&1
R=--recurse-submodules

tc f-default f : fetch
tc f-quiet f : fetch -q
tc f-dry f : fetch --dry-run
tc f-yes f : fetch $R
tc f-no f : fetch --no-recurse-submodules
tc f-value-bad f : fetch $R=bogus
tc f-porcelain f : fetch --porcelain $R
tc f-config f : -c fetch.recurseSubmodules=yes fetch
tc f-config-off f "$G config submodule.sm.fetchRecurseSubmodules false" fetch
tc f-config-module f "$G config -f .gitmodules submodule.sm2.fetchRecurseSubmodules true" fetch
tc f-jobs-negative f "$G config submodule.fetchJobs -1" fetch
tc f-jobs f : fetch -j 4 $R
tc f-emptied f "mv sm ../old-sm; mkdir sm" fetch
tc f-deinit f "$G submodule -q deinit -f sm" fetch
tc f-removed f "$G rm -q sm; $G commit -qm rm" fetch
tc f-renamed f "$G mv sm moved; $G commit -qm mv" fetch
tc f-moved-deinit f "cd ../super; $G mv sm2 moved; $G commit -qm mv; cd ../work; $G submodule -q deinit -f sm2" pull --no-rebase --no-edit
tc f-bad-url f "$G -C sm remote set-url origin /nonexistent" fetch $R
tc f-all f : fetch --all
tc f-two f "$G remote add two ../super" fetch --all $R
tc f-subdir f "mkdir d; cd d" fetch
tc f-inside f "cd sm" fetch $R
tc f-detached f "$G checkout -q --detach; $G -C sm checkout -q --detach" fetch
tc f-present f "$G -C sm fetch -q" fetch
tc f-names j : fetch
tc f-names-yes j : fetch $R
tc f-orphan o : fetch

tc p-check p : push --recurse-submodules=check
tc p-demand p : push --recurse-submodules=on-demand
tc p-only p : push --recurse-submodules=only
tc p-only-porcelain p : push --porcelain --recurse-submodules=only
tc p-only-quiet p : push -q --recurse-submodules=only
tc p-config p : -c submodule.recurse=true push
tc p-config-check p "$G config push.recurseSubmodules check" push
tc p-no p "$G config push.recurseSubmodules check" push --no-recurse-submodules
tc p-bad p : push --recurse-submodules=yes
tc p-dry p : push --dry-run --recurse-submodules=on-demand
tc p-dry-check p : push --dry-run --recurse-submodules=check
tc p-nested p "$G config push.recurseSubmodules on-demand; $G -C sm config push.recurseSubmodules on-demand" push
tc p-nested-check p "$G -C sm config push.recurseSubmodules check" push --recurse-submodules=on-demand
tc p-nested-only p "$G -C sm config push.recurseSubmodules only" push --recurse-submodules=on-demand
tc p-detached p "$G -C sm checkout -q --detach" push --recurse-submodules=on-demand
tc p-detached-commit p "$G -C sm checkout -q --detach; cd sm; echo z >z; $G add z; $G commit -qm z; cd ..; $G add sm; $G commit -qm z" push --recurse-submodules=on-demand
tc p-ref p : push --recurse-submodules=on-demand origin main:refs/heads/other
tc p-ref-missing p "$G -C sm branch -m other" push --recurse-submodules=on-demand origin main
tc p-url p : push --recurse-submodules=on-demand ../super main:refs/heads/other
tc p-remote-missing p "$G remote add two ../super" push --recurse-submodules=on-demand two main:refs/heads/other
tc p-reject p "cd ../sub; echo r >r; $G add r; $G commit -qm r" push --recurse-submodules=on-demand
tc p-deinit p "$G submodule -q deinit -f sm2; $G -C sm push -q; $G -C sm/in push -q" push --recurse-submodules=check
tc p-deinit-clean p "$G -C sm/in push -q origin main; $G -C sm push -q origin main; $G submodule -q deinit -f sm" push --recurse-submodules=check
tc p-all p : push --all --recurse-submodules=check
tc p-delete p "$G push -q origin main:refs/heads/x" push --delete --recurse-submodules=on-demand origin x
tc p-subdir p "mkdir d; cd d" push --recurse-submodules=on-demand
tc p-uptodate p "$G -C sm/in push -q origin main; $G -C sm push -q origin main; $G push -q" push --recurse-submodules=on-demand

# The work trees of the submodules follow a pull only with --recurse-submodules.
tc l-ff f : pull $R
tc l-ff-quiet f : pull -q $R
tc l-plain f : pull
tc l-config f "$G config submodule.recurse true" pull
tc l-rebase f : pull --rebase $R
tc l-rebase-local f "cd sm; echo k >k; $G add k; $G commit -qm k; cd ..; $G add sm; $G commit -qm k" pull --rebase $R
tc l-merge f "echo k >k; $G add k; $G commit -qm k" pull --no-rebase --no-edit $R
tc l-rebase-other f "echo k >k; $G add k; $G commit -qm k" pull --rebase $R
tc l-dirty-sm f "echo d >sm/f" pull $R
tc l-no f "$G config submodule.recurse true" pull --no-recurse-submodules
tc l-deinit f "$G submodule -q deinit -f sm2" pull $R

U="$G fetch -q --no-recurse-submodules; $G config submodule.recurse true"
tc l-s-merge f "$U" merge -q origin/main
tc l-s-rebase f "$U; $K" rebase -q origin/main
tc l-s-pick f "$U" cherry-pick origin/main

# Git lets this out: it cannot look into a submodule that is not checked out.
# ngit examines its git directory and refuses.
case unpopulated-unpushed in $ONLY)
  away "$W/r"; mkdir -p "$W/r"; cp -a "$W/p/." "$W/r/"
  find "$W/r" -name config -path '*work/.git*' -exec sed -i "s#$W/p/#$W/r/#g" {} +
  cd "$W/r/work" && $G submodule -q deinit -f sm
  before=$($G ls-remote origin)
  if ! "$NGIT" push --recurse-submodules=check >"$W/out" 2>&1 </dev/null &&
     grep -q '^  sm$' "$W/out" && [ "$before" = "$($G ls-remote origin)" ]; then pass=$((pass+1)); else
    fail=$((fail+1)); echo "FAIL unpopulated-unpushed"; head "$W/out"; fi ;;
esac

K="echo k >k; $G add k; $G commit -qm k"
# pull --rebase does not look at submodules when it asks for a clean tree.
B="cd sm; echo k >k; $G add k; $G commit -qm k; cd .."
tc l-dirty-head f "$B" pull --rebase
tc l-dirty-head-staged f "$B; $G add sm" pull --rebase
tc l-dirty-head-rec f "$B" pull --rebase $R
tc l-dirty-content f "echo d >sm/f" pull --rebase
tc l-dirty-head-diverged f "$K; $B" pull --rebase
tc l-dirty-head-autostash f "$K; $B" pull --rebase --autostash
tc l-dirty-head-diverged-staged f "$K; $B; $G add sm" pull --rebase
tc l-dirty-head-config f "$B; $G config pull.rebase true" pull

# A second submodule with a blank and Japanese name gets the new commits.
{ base pj 'sub 日本'; cd work; (cd 'sub 日本'; $G checkout -q main; echo m >m; $G add m; $G commit -qm m)
  $G add 'sub 日本'; $G commit -qm sup; } >/dev/null 2>&1
tc n-push-check pj : push --recurse-submodules=check
tc n-push-demand pj : push --recurse-submodules=on-demand
tc n-pull j : pull $R
tc n-pull-rebase j "$K" pull --rebase $R

# A linked work tree, -C and empty repositories.
WT="$G worktree add -q ../wt -b wb origin/main; cd ../wt; $G submodule update -q --init --recursive"
tc w-fetch f "$WT" fetch $R
tc w-pull f "$WT" pull $R origin main
tc w-push p "$G worktree add -q ../wt -b wb; cd ../wt; $G submodule update -q --init --recursive" push --recurse-submodules=on-demand origin wb
tc c-fetch f "cd .." -C work fetch $R
tc c-fetch-sm f : -C sm fetch $R
tc c-pull f "cd .." -C work pull $R
tc c-push p "cd .." -C work push --recurse-submodules=on-demand
tc e-fetch f "$G init -q ../e; cd ../e; $G remote add origin ../super" fetch $R
tc e-pull f "$G init -q ../e; cd ../e; $G remote add origin ../super" pull $R origin main
tc e-push f "$G init -q ../e; cd ../e; $G remote add origin ../super" push --recurse-submodules=on-demand origin main

# Untrusted paths, names and protocols.
tc x-link f "mv sm ../../sm-real; ln -s ../../sm-real sm" fetch $R
tc x-link-push p "mv sm ../../sm-real; ln -s ../../sm-real sm" push --recurse-submodules=check
tc x-dotdot f "printf '[submodule \"../x\"]\n\tpath = x\n\turl = ../sub\n' >>.gitmodules" fetch $R
tc x-dash-url f "$G config -f .gitmodules submodule.sm.url -- -u" fetch $R
tc x-protocol-fetch f "$G -C sm config protocol.file.allow never" fetch $R
tc x-protocol-user f : -c protocol.file.allow=user fetch $R
tc x-protocol-push p "$G -C sm config protocol.file.allow never" push --recurse-submodules=on-demand
tc x-protocol-pull f "$G -C sm config protocol.file.allow never" pull $R

echo "submodule-transport: $pass passed, $fail failed"
[ $fail -eq 0 ]
