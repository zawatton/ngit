#!/bin/sh
# Compare pulls and fetches from several remotes, rebasing pulls after a forced
# update, and pushes from shallow clones with Git.  Usage: pull-remotes.sh NGIT
NG=$(realpath "$1"); top=$(mktemp -d); trap 'rm -rf "$top"' EXIT; cd "$top" || exit 1
export HOME="$top" LC_ALL=C TZ=UTC GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1 GIT_EDITOR=true \
  GIT_AUTHOR_NAME=a GIT_AUTHOR_EMAIL=a@x GIT_COMMITTER_NAME=a GIT_COMMITTER_EMAIL=a@x \
  GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
git init -q -b main src
for i in 1 2 3; do echo $i > src/f; git -C src add f; git -C src commit -qm c$i; done
git -C src branch b1; git -C src branch b2 HEAD~1
n=0 bad=0
T(){ # setup | command; both sides run in folders of the same name length
  n=$((n+1))
  for w in g n; do
    mkdir $w$n; X=git; [ $w = n ] && X=$NG
    ( cd $w$n || exit 1
      git clone -q --bare ../src srv.git; git clone -q --bare ../src two.git
      eval "$1" >/dev/null 2>&1; eval "$2" > o 2>&1; echo "status $?" >> o
      { cat o cl/.git/shallow srv.git/shallow 2>/dev/null
        # Parallel fetches append to FETCH_HEAD in the order in which they end.
        sort cl/.git/FETCH_HEAD 2>/dev/null
        git -C cl config --local --list | grep '^branch'
        git -C cl log -g --all --format='%gd %gs'
        git -C cl log --all --format='%T %s' | sort
        git -C srv.git for-each-ref; } 2>&1 | sed "s,$PWD,BASE,g" > ../$w.out )
  done
  cmp -s g.out n.out || { bad=$((bad+1)); echo "differs: [$1] $2"; diff g.out n.out | head -${LINES_SHOWN:-6}; }
  rm -rf "$top/g$n" "$top/n$n"
}
C='git clone -q file://$PWD/srv.git cl; git -C cl remote add two ../two.git; git -C cl config remotes.grp "origin two"'
back='git -C cl reset -q --hard HEAD~1'
local='echo x > cl/new; git -C cl add new; git -C cl commit -qm local'
forced='git -C srv.git update-ref refs/heads/main refs/heads/b2'

# The upstream is recorded in a dry run too.
for r in HEAD +HEAD b1 main b2:refs/x/z; do for o in "" --dry-run; do
  T "$C" "\$X -C cl fetch $o --set-upstream origin $r"
done; done
# Several remotes: FETCH_HEAD selects what is merged.
for a in "" --rebase "--no-rebase --no-edit" --ff-only -q; do
  for s in --all "--all -j3" grp two "origin main b1" "--all --append"; do T "$C; $back" "\$X -C cl pull $a $s"; done
  T "$C; $back; git -C cl config fetch.all true" "\$X -C cl pull $a"
done
# A rebasing pull drops what a forced update removed.
for a in --rebase --rebase=merges "-r --autostash" "--rebase --all" "--rebase origin" "--rebase origin main" \
         "--rebase origin b1" "--rebase two main" "--rebase origin refs/heads/main" "--no-rebase --no-edit"; do
  T "$C; $local; $forced" "\$X -C cl pull $a"; T "$C; $forced" "\$X -C cl pull $a"
done
# Options, reflog text, refspecs.
for a in -j3 -ft -pf -fj2 "-j 2" -4q -rq -nq -fz -rmerges -rfalse -rtrue --rebase=1 --rebase=bad --rebase=preserve; do
  T "$C; $back" "\$X -C cl pull $a"
done
for a in "" --all --rebase; do T "$C; $back" "GIT_REFLOG_ACTION=mine \$X -C cl pull $a"; done
for a in "origin +^main" "origin +^b1 main" "origin ^b1"; do T "$C" "\$X -C cl push $a"; done
# A shallow boundary that no ref of the server reaches is recorded there.
D='git clone -q --depth=1 --no-single-branch file://$PWD/srv.git cl; git -C srv.git config receive.shallowUpdate true'
for q in "" "for b in main b1; do git -C srv.git update-ref refs/heads/\$b b2; done"; do
  for p in "origin main:new" "-f origin main" "-f --atomic origin main"; do
    T "$D; $q" "\$X -C cl push $p"; T "$D; $q; $local" "\$X -C cl push $p"
  done
done
echo "pull-remotes: $n cases, $bad differ"
[ $bad = 0 ]
