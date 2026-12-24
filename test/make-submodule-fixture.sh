#!/bin/sh
# Create a superproject with submodules in DIR: repo/sm (with the nested
# submodule repo/sm/inner), repo/"dir/s m" and plain files.  Git only.
set -eu
dir=${1:?usage: make-submodule-fixture.sh DIR}
export GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null GIT_AUTHOR_NAME=Test \
    GIT_AUTHOR_EMAIL=test@example.org GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.org \
    GIT_AUTHOR_DATE='1700000000 +0900' GIT_COMMITTER_DATE='1700000000 +0900'
mkdir -p "$dir/home"
cd "$dir"
add() { git -c protocol.file.allow=always submodule --quiet add "$@"; }
git init -q -b main inner
(cd inner && echo i1 >i && git add i && git commit -qm 'inner one' && echo i2 >>i && git commit -qam 'inner two')
git init -q -b main lib
(cd lib && echo l1 >l && echo t >tracked && git add . && git commit -qm 'lib one' &&
    add ../inner inner && git commit -qm 'lib two: add inner' && echo l2 >>l && git commit -qam 'lib three')
git init -q -b main repo
cd repo
echo a >a && mkdir dir && echo k >dir/keep && git add . && git commit -qm base
add ../lib sm
add ../inner 'dir/s m'
git -c protocol.file.allow=always submodule --quiet update --init --recursive
git commit -qm 'add submodules'
(cd sm && git checkout -q -b work && echo l3 >>l && git commit -qam 'lib four')
git commit -qam 'move sm forward'
