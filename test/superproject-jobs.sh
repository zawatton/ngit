#!/bin/sh
# rev-parse --show-superproject-working-tree, pull into an unborn branch,
# remote add -f and submodule clones with --jobs.  Both programs run at the
# same path; output, status and state are compared.
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
ngit=${NGIT:-$root/bin/ngit}
work=$(mktemp -d "${TMPDIR:-/tmp}/ngit-sj.XXXXXX") || exit 1
trap 'rm -rf "$work"' EXIT
export GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
export GIT_AUTHOR_NAME=a GIT_AUTHOR_EMAIL=a@b GIT_COMMITTER_NAME=a GIT_COMMITTER_EMAIL=a@b
export GIT_AUTHOR_DATE='@1700000000 +0000' GIT_COMMITTER_DATE='@1700000000 +0000'
pass=0 fail=0
allow='-c protocol.file.allow=always'

# The fixtures.
git init -q -b main "$work/src"
(cd "$work/src" && echo x >f && mkdir d && echo y >d/g && git add . && git commit -qm c1 && git tag t1)
git init -q -b main "$work/super"
for i in 1 2 3 4 5; do
  git init -q -b main "$work/s$i"
  (cd "$work/s$i" && echo "$i" >f && git add f && git commit -qm c)
  (cd "$work/super" && git $allow submodule add -q "../s$i" "m $i" 2>/dev/null)
done
(cd "$work/super" && git commit -qm s && mkdir -p plain && git init -q plain/nested)
git init -q --bare "$work/bare.git"

# compare NAME SETUP SCRIPT: SCRIPT runs in $work/w with $G as the program.
compare() {
  name=$1 setup=$2 script=$3
  for G in git "$ngit"; do
    rm -rf "$work/w"
    mkdir "$work/w"
    (cd "$work/w" && eval "$setup") >/dev/null 2>&1 </dev/null
    (cd "$work/w" && eval "$script") >"$work/out" 2>&1 </dev/null
    if [ "$G" = git ]; then mv "$work/out" "$work/expected"; fi
  done
  if cmp -s "$work/expected" "$work/out"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1))
    echo "FAIL: $name"
    diff "$work/expected" "$work/out" | head -20
  fi
}

superproject='for d in "super/m 1" super super/plain/nested src bare.git super/.git "super/.git/modules/m 1"; do
  (cd "$work/$d" && "$G" rev-parse --show-superproject-working-tree); echo "$d $?"; done'
compare superproject : "$superproject"

state='echo "rc=$?"; git status --porcelain -b 2>&1; git for-each-ref; cat f d/g d 2>/dev/null
git config --get-regexp "remote|branch"; cat .git/FETCH_HEAD 2>/dev/null; git reflog 2>/dev/null'
unborn='git init -q -b main . && git remote add origin ../src'
for c in ':' 'echo mine >f' 'echo mine >f; git add f' 'echo x >f' 'echo z >d' 'echo o >other; git add other'; do
  compare "unborn pull: $c" "$unborn; $c" '"$G" pull origin main; '"$state"
done
compare "unborn pull --rebase" "$unborn" '"$G" pull --rebase origin main; '"$state"
compare "unborn pull --rebase, staged" "$unborn; echo s >s; git add s" '"$G" pull --rebase origin main; '"$state"
compare "unborn pull --ff-only" "$unborn" '"$G" pull --ff-only origin main; '"$state"
compare "unborn pull, two heads" "$unborn; git -C ../src branch -f other" '"$G" pull origin main other; echo $?'
compare "remote add -f" 'git init -q .' '"$G" remote add -f up ../src; '"$state"
compare "remote add --fetch, after the url" 'git init -q .' '"$G" remote add up ../src --fetch; '"$state"
compare "remote add -f, bad url" 'git init -q .' '"$G" remote add -f up ../nothing >/dev/null 2>&1; '"$state"

clone='git clone -q ../super c && cd c'
after='echo "rc=$?"; git submodule status; git config --get-regexp submodule | sort
for i in 1 2 3 4 5; do cat "m $i/f" "m $i/.git"; done'
# Without --jobs the output is that of a sequential run, byte for byte; with
# it, the order of Git's messages is not fixed.
up='"$G" '"$allow"' submodule update --init'
compare "update" "$clone" "$up"' 2>&1; '"$after"
compare "clone --recurse-submodules" : '"$G" '"$allow"' clone --recurse-submodules ../super c 2>&1; cd c; '"$after"
compare "existing git directories" "$clone; git $allow submodule update --init; git submodule deinit -f 'm 2' 'm 4'" "$up"' 2>&1; '"$after"
for bad in 'm 1' 'm 3' 'm 5'; do
  compare "a failing clone: $bad" "$clone; git submodule init; git config 'submodule.$bad.url' \"\$work/nothing\"" \
    '"$G" '"$allow"' submodule update 2>&1; echo $?; ls "m 2" "m 4"; ls ../c/.git/modules'
done
compare "two failing clones" "$clone; git submodule init; git config 'submodule.m 2.url' \"\$work/nothing\"; git config 'submodule.m 4.url' \"\$work/none\"" \
  '"$G" '"$allow"' submodule update 2>&1; echo $?; ls "m 5"; ls .git/modules'
compare "a symbolic link in a path" "$clone; rmdir 'm 3'; ln -s .. 'm 3'" "$up"' 2>&1; echo $?; ls .git/modules'
for jobs in '--jobs 3' '--jobs=0' '--jobs 100'; do
  compare "update $jobs" "$clone" "$up $jobs"' >log 2>&1; r=$?; sort log; (exit $r); '"$after"
done
compare "submodule.fetchJobs" "$clone; git config submodule.fetchJobs 3" "$up"' >log 2>&1; r=$?; sort log; (exit $r); '"$after"
compare "negative fetchJobs" "$clone; git submodule init; git config submodule.fetchJobs -2" '"$G" '"$allow"' submodule update; echo $?'
compare "a failing clone --jobs" "$clone; git submodule init; git config 'submodule.m 3.url' \"\$work/nothing\"" '"$G" '"$allow"' submodule update --jobs 3 >log 2>&1; echo $?; grep -c Retry log; grep "second time" log; ls "m 3"'
compare "protocol refused" "$clone" '"$G" submodule update --init --jobs 3 >log 2>&1; echo $?; grep -c "not allowed" log; ls "m 1"'
compare "clone --jobs" : '"$G" '"$allow"' clone -q --recurse-submodules --jobs 3 ../super c; cd c; '"$after"

# SIGINT during parallel clones leaves no child and no temporary file.
rm -rf "$work/w"
mkdir "$work/w" "$work/w/tmp"
(cd "$work/w" && git clone -q ../super c) >/dev/null 2>&1
if TMPDIR="$work/w/tmp" python3 -I - "$ngit" "$work/w/c" <<'PY'
import os, signal, subprocess, sys, time
p = subprocess.Popen([sys.argv[1], "-c", "protocol.file.allow=always", "submodule",
                      "update", "--init"], cwd=sys.argv[2], start_new_session=True,
                     stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
# Wait for the first clone to have begun.
for _ in range(1000):
    if os.path.isdir(os.path.join(sys.argv[2], ".git", "modules")):
        break
    time.sleep(0.005)
os.killpg(p.pid, signal.SIGINT)
status = p.wait(30)
time.sleep(1)
try:
    os.killpg(p.pid, 0)
    sys.exit("a child is left")
except ProcessLookupError:
    pass
if status == 0:
    sys.exit("finished before the signal")
left = os.listdir(os.environ["TMPDIR"])
if left:
    sys.exit("temporary files left: %s" % left)
PY
then pass=$((pass + 1)); else fail=$((fail + 1)); echo "FAIL: SIGINT"; fi

echo "superproject-jobs: $pass passed, $fail failed"
[ "$fail" -eq 0 ]
