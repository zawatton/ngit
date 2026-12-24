#!/bin/sh
# git bundle and bundle files as a transport: run each case with git and ngit
# at the same path and compare output, status, refs, FETCH_HEAD and config.
set -u
ulimit -v 8388608
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
root=$(dirname -- "$here")
export GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null GIT_AUTHOR_NAME=T GIT_AUTHOR_EMAIL=t@e \
    GIT_COMMITTER_NAME=T GIT_COMMITTER_EMAIL=t@e LC_ALL=C.UTF-8
sh "$root/tools/build-elc.sh" || exit 1
work=$(mktemp -d "${TMPDIR:-/tmp}/ngit-bundle-test.XXXXXX") || exit 1
trap 'rm -rf "${work:?}"' EXIT
export HOME="$work/home"
# Commits made by the cases themselves must not depend on the clock.
export GIT_AUTHOR_DATE="1700000000 +0900" GIT_COMMITTER_DATE="1700000000 +0900"
mkdir -p "$HOME" "$work/fixture" || exit 1
(
    cd "$work/fixture" && git init -q -b main repo && cd repo || exit 1
    t=1700000000
    c() { t=$((t+100)); export GIT_AUTHOR_DATE="$t +0900" GIT_COMMITTER_DATE="$t +0900"; echo "$1" >>"$2"; git add .; git commit -qm "$1"; }
    c one a; c two a; git tag v1; c three b; git tag -a -m ann v2; git branch side; c four a
    git checkout -q side; c 'side subject' s; git checkout -q main
    git merge -q --no-ff -m merge side; c five a; git tag -a -m ann3 v3
    git bundle create -q ../all --all; git bundle create -q ../inc v1..main side
) || exit 1
cases=0 failed=0
t() {
    cases=$((cases+1))
    for side in git ngit; do
        mkdir -p "$work/run" && cp -a "$work/fixture/." "$work/run/" || exit 1
        if [ $side = git ]; then G=git; else G=$root/bin/ngit; fi
        (cd "$work/run/repo" || exit 1; eval "$1"; echo "status $?") >"$work/$side.out" 2>&1 </dev/null
        rm -rf "${work:?}/run"
    done
    cmp -s "$work/git.out" "$work/ngit.out" || {
        failed=$((failed+1)); echo "FAIL $1"; diff "$work/git.out" "$work/ngit.out" | head -12; }
}
show='sed "/^\$/q" ../h; git bundle verify ../h'
for args in main --all v1..main v1..v2 '--since=1700000500 --all' '-2 main side v2' '--branches --tags' \
    'main..main' '--version=3 main' 'main main refs/heads/main' 'HEAD main~2..side' 'v3 v2 ^v2^{commit}' \
    'v1...side' 'side^!' '@' '--since=1700000700 --tags' 'main -- a' 'nosuch'; do
    case $args in --version*) a="--version=3 ../h main" ;; *) a="../h $args" ;; esac
    t "\$G bundle create $a; echo \$?; $show"
done
t 'printf "main\n^v1\n" | $G bundle create ../h --stdin; sed "/^$/q" ../h'
t 'mkdir sub; cd sub; $G bundle create rel HEAD; ls; $G bundle verify rel; $G bundle list-heads rel'
t 'git worktree add -q ../wt side; cd ../wt; $G bundle create rel --all; sed "/^$/q" rel'
t 'git branch ブランチ; $G bundle create "../sp ace" ブランチ; $G -C .. bundle list-heads "sp ace"'
t 'git init -q ../e; cd ../e; $G bundle create ../z --all; $G bundle verify ../inc; echo $?; $G bundle unbundle ../inc; echo $?; $G bundle list-heads ../inc'
t '$G bundle verify ../all; $G bundle verify -q ../inc; $G bundle unbundle ../inc; $G bundle list-heads - <../all; git fsck'
t 'cd ..; printf "# v4 git bundle\n\n" >t1; printf "# v3 git bundle\n@foo\n\n" >t2; printf "# v2 git bundle\ngarbage\n\n" >t3; head -c 100 all >t4; head -c -30 all >t5; for f in t1 t2 t3 t4 t5; do $G -C repo bundle verify ../$f; $G -C repo bundle unbundle ../$f; echo $?; done'
t '$G bundle; $G bundle foo; $G bundle -h; $G bundle create -h; $G bundle verify -h; $G bundle verify; $G bundle create; $G bundle create -z x; $G bundle --git-completion-helper; $G bundle create --git-completion-helper; $G bundle verify nosuch'
state='cat .git/FETCH_HEAD; git for-each-ref; cat .git/config'
t "\$G ls-remote ../all; \$G ls-remote -h ../all; \$G ls-remote file://\$PWD/../all"
t "git init -q ../f; cd ../f; git commit -q --allow-empty -m b; \$G fetch ../all; $state; \$G fetch ../all 'refs/heads/*:refs/remotes/b/*'; \$G remote add bu ../all; \$G fetch bu; \$G fetch --prune bu; $state"
t "git init -q ../f; cd ../f; \$G fetch ../inc 'refs/heads/*:refs/remotes/b/*'; echo \$?; git pull -q ../repo v1; \$G fetch ../inc side; \$G pull ../all main; $state"
for args in all inc '-b side all' '--bare all' '--mirror all' '--no-checkout all'; do
    t "cd ..; \$G clone $args c; echo \$?; test -d c && { cd c; $state; git symbolic-ref HEAD; }"
done
echo "bundle-command: $((cases-failed))/$cases passed"
[ $failed = 0 ]
