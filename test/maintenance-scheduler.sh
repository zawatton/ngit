#!/bin/sh
# Compare start/stop only against a fake scheduler; never reach host services.
. /tmp/nelisp-cloud/env
. /tmp/ngit/env.sh
export TMPDIR=/tmp
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
out=$(mktemp -d)
cd "$(mktemp -d)" || exit 1
fake=$PWD/fake-scheduler
mkdir -p "$fake"
cat >"$fake/systemctl" <<'SH'
#!/bin/sh
echo "systemctl $*" >>"$SCHED_LOG"
case "$*" in *"list-timers"*) exit 0;; *) exit 0;; esac
SH
cat >"$fake/crontab" <<'SH'
#!/bin/sh
case "$1" in
  -l) echo 'crontab list' >>"$SCHED_LOG"; if test -f "$CRONTAB_STATE"; then cat "$CRONTAB_STATE"; else exit 1; fi ;;
  -r) echo 'crontab remove' >>"$SCHED_LOG"; rm -f "$CRONTAB_STATE" ;;
  *) echo 'crontab install' >>"$SCHED_LOG"; cp "$1" "$CRONTAB_STATE" ;;
esac
SH
chmod +x "$fake/systemctl" "$fake/crontab"

run_pair() {
  engine=$1
  (cd "$(mktemp -d)" || exit 1
   export GIT_CONFIG_GLOBAL="$PWD/global-config" GIT_CONFIG_NOSYSTEM=1
   export GIT_AUTHOR_NAME=A GIT_AUTHOR_EMAIL=a@x GIT_COMMITTER_NAME=C GIT_COMMITTER_EMAIL=c@x
   export PATH="$fake:$PATH" SCHED_LOG="$out/$engine.scheduler" CRONTAB_STATE="$out/$engine.crontab"
   /tmp/git-ref/bin/git init -q
   /tmp/git-ref/bin/git config user.name A
   /tmp/git-ref/bin/git config user.email a@x
   printf 'fixture\n' > tracked
   /tmp/git-ref/bin/git add tracked
   /tmp/git-ref/bin/git commit -qm fixture
   if test "$engine" = git; then command=/tmp/git-ref/bin/git; else command=/tmp/ngit/bin/ngit; fi
   "$command" maintenance start >"$out/$engine.start.out" 2>"$out/$engine.start.err"
   echo $? >"$out/$engine.start.status"
   "$command" maintenance stop >"$out/$engine.stop.out" 2>"$out/$engine.stop.err"
   echo $? >"$out/$engine.stop.status")
}

run_pair git
run_pair ngit
for action in start stop; do
  cmp -s "$out/git.$action.out" "$out/ngit.$action.out"
  cmp -s "$out/git.$action.err" "$out/ngit.$action.err"
  cmp -s "$out/git.$action.status" "$out/ngit.$action.status"
done
cmp -s "$out/git.scheduler" "$out/ngit.scheduler"
cmp -s "$out/git.crontab" "$out/ngit.crontab"
echo 'maintenance-scheduler: fake scheduler start/stop matched'
