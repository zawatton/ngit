#!/bin/sh
# Options of the commands that look at a repository, against git: the marker
# --end-of-options, shortlog options after paths, grep -L, cat-file
# --batch-command, describe of a blob, worktree lock/unlock/move/repair (also
# of work trees changed behind git's back) and remote show. Compares output, messages, status, refs, config and files.
# NGIT_ONLY=grep,remote limits the groups; NGIT_JOBS sets the parallel runs.
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
NGIT=${NGIT:-$root/bin/ngit} exec python3 - <<'PY'
import os, shutil, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor
ngit = os.environ['NGIT']
only = set(filter(None, os.environ.get('NGIT_ONLY', '').split(',')))
tmp = tempfile.mkdtemp(prefix='inspection-options-')
env = {k: v for k, v in os.environ.items() if not k.startswith('GIT_')}
env.update(HOME=tmp, GIT_CONFIG_GLOBAL='/dev/null', GIT_CONFIG_NOSYSTEM='1', LC_ALL='C.UTF-8', GIT_PAGER='cat', GIT_EDITOR='true')
for who in ('AUTHOR', 'COMMITTER'):
    env.update({f'GIT_{who}_NAME': 'A', f'GIT_{who}_EMAIL': 'a@e', f'GIT_{who}_DATE': '1700000000 +0000'})
top = tmp + '/fixture'; os.makedirs(top)
fixture = r'''
git init -q -b main r; cd r; mkdir d
printf 'one\ntwo\n' >f; printf 'two\nthree\n' >d/g; printf 'x\0two\n' >bin; : >empty; echo q >"d/é h"; ln -s f link; ln -s none broken
git add -A; git commit -qm 'first'; git tag -am 'version one' v1
echo three >>f; GIT_AUTHOR_NAME=Bo GIT_AUTHOR_EMAIL=b@e git commit -qam 'second'; git tag light
git checkout -q -b side; echo s >s; git add s; GIT_COMMITTER_NAME=Cy git commit -qm 'side work'; git checkout -q main
printf 'one\ntwo\n' >again; git add again; GIT_AUTHOR_NAME=Bo GIT_AUTHOR_EMAIL=b@e git commit -qm 'third [PATCH] thing'
git merge -q --no-edit side; echo four >>f; git commit -qam 'fourth'
git update-ref refs/heads/-x HEAD~1; git update-ref refs/heads/--all HEAD~2
echo loose >new; echo two >>empty
'''
subprocess.run(['sh', '-ec', fixture], cwd=top, env=env, check=True, capture_output=True)
groups = {}
# The steps are shell lines; $G is the program under test, git prepares.
groups['end'] = '''$G log --end-of-options
$G log --oneline --end-of-options -x
$G log --oneline --end-of-options --all
$G log --oneline --end-of-options main -- f
$G log --oneline --end-of-options main f
$G log --oneline --end-of-options -x f
$G log --oneline --end-of-options -x --all
$G log --oneline --end-of-options ^-x main
$G log --oneline --end-of-options -x..main
$G log --oneline --end-of-options --nope
$G log --oneline --end-of-options -n1
$G log --oneline --end-of-options -- f
$G log --oneline --end-of-options -- -x
$G log --oneline -- --end-of-options
$G log --oneline main --end-of-options side
$G log --oneline --end-of-options --end-of-options
$G log --oneline --end-of-options main -n1
$G log --end-of-options f
$G show --end-of-options -x
$G show -s --oneline --end-of-options -x --all
$G show --end-of-options --nope
$G show --stat --end-of-options main:f
$G show --end-of-options -x:f
$G diff --end-of-options -x main
$G diff --end-of-options --all
$G diff --stat --end-of-options -x..main -- f
$G diff --end-of-options f
$G diff --end-of-options --stat
$G diff --cached --end-of-options -x
$G rev-list --end-of-options -x
$G rev-list --count --end-of-options --all
$G rev-list --end-of-options --nope
$G rev-list --end-of-options
$G rev-parse --end-of-options -x
$G rev-parse --verify --end-of-options -x
$G rev-parse --verify -q --end-of-options --nope
$G rev-parse --end-of-options --all
$G rev-parse --end-of-options main --short
$G rev-parse --end-of-options -- f
$G rev-parse --short --end-of-options main
$G rev-parse --end-of-options
$G shortlog -s --end-of-options -x
$G shortlog --end-of-options --all
$G branch --end-of-options n main
$G branch --end-of-options n -x
$G branch -d --end-of-options -x
$G branch --end-of-options --list
$G tag --end-of-options t -x
$G tag --end-of-options -t
$G checkout --end-of-options side
$G checkout --end-of-options -x
$G checkout --end-of-options -- f
$G switch --end-of-options side
$G restore --end-of-options empty
$G reset --end-of-options main
$G reset --hard --end-of-options -x
$G reset --end-of-options --hard
$G merge-base --end-of-options -x main
$G cat-file -t --end-of-options -x
$G cat-file --end-of-options blob main:f
$G ls-tree --end-of-options -x
$G ls-files --end-of-options f
$G add --end-of-options new
$G add --end-of-options -n
$G rm --cached --end-of-options f
$G mv --end-of-options f moved
$G commit -m m --end-of-options empty
$G merge --end-of-options -x
$G describe --tags --end-of-options -x
$G grep --end-of-options two
$G grep -e two --end-of-options -x
$G grep --end-of-options two main
$G status --end-of-options f
$G stash --end-of-options
$G stash push --end-of-options empty
$G blame --end-of-options f
$G blame -s --end-of-options -x f
$G blame -s --end-of-options -x -- f
$G show-ref --end-of-options main
$G for-each-ref --end-of-options refs/tags
$G symbolic-ref --end-of-options HEAD
$G config --end-of-options user.x
$G hash-object --end-of-options f
$G clean -n --end-of-options
$G cherry-pick --end-of-options light
$G revert --no-edit --end-of-options -x
$G name-rev --end-of-options -x
$G reflog show --end-of-options main
$G format-patch --stdout --end-of-options -x
$G bisect start --end-of-options
$G ls-remote --end-of-options .
$G update-index --end-of-options f'''
groups['shortlog'] = '''$G shortlog HEAD f -s
$G shortlog HEAD -s f
$G shortlog f -s
$G shortlog -s HEAD -- f
$G shortlog HEAD -- f -s
$G shortlog HEAD f -s -n
$G shortlog HEAD f -sne
$G shortlog -sn main side
$G shortlog main ^side -s
$G shortlog main -c -s
$G shortlog main f --committer -s
$G shortlog main f -n1
$G shortlog main -n1 -s
$G shortlog main f --no-merges
$G shortlog main --no-merges -s
$G shortlog main f --author=Bo
$G shortlog main --author=Bo -s
$G shortlog main f --format=%h
$G shortlog main --format='%h %s' -e
$G shortlog main -w20,2,4
$G shortlog main f -w
$G shortlog main -w0 -s
$G shortlog main -wx
$G shortlog main --group=committer -s
$G shortlog main f --group=author --group=committer -s
$G shortlog main --group=trailer:x -s
$G shortlog main --group=format:%an -s
$G shortlog main --group=%ae -s
$G shortlog main --group=nope
$G shortlog main --since=2020-01-01 -s
$G shortlog main f --nope
$G shortlog main --nope
$G shortlog main nofile -s
$G shortlog nofile
$G shortlog -s main d
$G shortlog -s -- d
$G shortlog -s --all
$G shortlog -s --branches f
$G shortlog -s -2 main
$G shortlog main -2 -s
$G shortlog main -s -z
$G shortlog --summary --numbered --email main f
$G shortlog --no-summary main f -s --no-summary
$G shortlog -s main --max-count=2
$G shortlog -s main --skip 1
$G shortlog -h main
git log | $G shortlog
git log | $G shortlog -s
git log | $G shortlog -se -n
git log | $G shortlog -s f
git log --format=raw | $G shortlog -s -c
$G shortlog -s main f d
$G shortlog -s main -- nofile
$G shortlog --date=short main -s
$G shortlog --grep=second main -s
$G shortlog main f --reverse -s'''
groups['grep'] = r'''$G grep -L two
$G grep -L one
$G grep --files-without-match two
$G grep --files-without-match two main
$G grep -L two main side
$G grep -L -e one main -- d f
$G grep -L zzz
$G grep -L -v two
$G grep -L -z two
$G grep -L -i TWO
$G grep -L -w tw
$G grep -L --cached two
$G grep -L --untracked two
$G grep -L --no-index two
$G grep -L -q two
$G grep -L -q zzz -- f
$G grep -L -c two
$G grep -c -L two
$G grep -L -l two
$G grep -l -L two
$G grep -L -n two
$G grep -L -o two
$G grep -L -I two
$G grep -L -a two
$G grep -L --and -e two
$G grep -L -e two --and -e one
$G grep -L -e two --or -e one
$G grep -L --not -e two
$G grep -L --all-match -e two -e one
$G grep -L -F two d
$G grep -L -P two
$G grep -L -E 'two|one'
$G grep -L --heading two
$G grep -L --break two
$G grep -L -h two
$G grep -L -H two
cd d; $G grep -L two
cd d; $G grep -L --full-name one
cd d; $G grep -L one ..
cd d; $G grep -L one main -- ..
$G grep -L --color two
$G grep -L --color=always one main
$G grep -L -m 1 two
$G grep -L --max-count=0 two
$G grep -L -A1 two
$G grep -L -W two
$G grep -L --max-depth 0 two
$G grep -L --name-only two
$G grep --name-only -L two
$G grep --no-files-without-match two
$G grep -L --no-files-without-match two
$G grep -L two -- nofile
$G grep -L two nofile
$G grep -L
$G grep -L --threads=2 two
$G grep --threads=1 two
$G grep --threads=1 -n two
$G grep --threads=1 --color=never two
$G grep --threads=1 -h two
$G grep --threads=1 --full-name two
$G grep --threads=1 -c two
$G grep --threads=1 -l two
$G grep --threads=1 -m 1 two
$G grep --threads=1 --max-depth 0 two
$G grep --threads=1 --no-index two
$G grep --threads=1 --untracked two
$G grep --threads=1 zzz
$G grep --threads=1 -n zzz
$G grep --threads=0 two
$G grep --threads +1 two
$G grep --threads=-2 two
$G grep --threads=2147483648 two
$G grep --threads=0x2 two
$G grep --threads=2 --no-threads two
$G grep --threads=2 --cached two
$G grep --threads=2 two main side
$G grep --threads=2 -C1 two
$G grep --threads=2 --break --heading two
$G grep --threads=2 -C1 two main side
$G grep --threads=2 -Ocat two -- f
$G grep --threads=2 -Ocat --cached two
$G grep --threads=2 -Ocat two main
$G grep --threads=2 -Ocat --cached -m0 two
$G -c grep.threads=2 grep --cached two
$G -c grep.threads=2 grep two main
$G -c grep.threads=2 grep -Ocat two main
$G -c grep.threads=2 grep --threads=1 -Ocat two main
$G -c grep.threads=-2 grep --threads=1 two
$G -c grep.threads=bad grep two
$G -c color.grep=always grep --threads=1 two
$G -c color.grep=always grep --threads=1 --color=never two
$G -c color.grep=bad grep --color=never two
$G -c color.grep=bad -c color.grep=never grep two
$G -c color.ui=bad -c color.grep=never grep two
$G -c color.grep=always grep --no-color two main
$G -c color.ui=always -c color.grep=never grep two
$G grep --color=bad two
cd d; $G grep --full-name -m1 -nz two
$G grep -m1 -cz two
$G grep -m1 -C2 -nz two
$G grep --heading --break -C2 two
$G grep -I -L -z zzz
$G grep -L --all-match zzz
$G grep --all-match -e two -e three
$G grep -e two --and --not -e three
$G grep -n --not -e two --and -e three
$G grep -L -v -e two --or -e one
printf 'two two\r\nTWO\nctwo two!\ntwo' >f; $G grep -w -i -m2 -nz two -- f
printf 'two two\r\nTWO\nctwo two!\ntwo' >f; $G grep -w -m2 -nz two -- f
printf 'two two\r\nTWO\nctwo two!\ntwo' >f; $G grep --heading -C1 -n -z two -- f
printf 'zero\nTWO\r\nlast two' >f; $G grep --full-name -i -C1 two -- f
printf '\377two\r\n\303\251two\nlast two' >f; $G grep --heading -C1 -w two -- f
printf '\377zero\r\n\303\251two\nlast two' >f; $G grep -v -m1 -n two -- f
printf 'intro\n\nfunc()\n  two\n  three\n\nother()\n  four' >f; $G grep -W -m1 -n two -- f
printf 'two\nthree\n' >f; $G grep -nE 'two[[:space:]]*three|two' -- f
$G grep --threads=2 -Ofalse two -- f
$G grep -Ongit-missing-test-pager two -- f
$G grep -L -f f
$G grep -l two
$G grep -lz two
$G grep -L two main:d
$G -c core.quotepath=false grep -L two
$G grep -L -O two'''
batch = [
 r'info main', r'contents main:f', r'info main\ncontents main:f\ninfo v1', r'info nothing', r'contents nothing', r'info main:nothing\ninfo main', r'flush',
 r'', r'\n', r'nope main', r'info', r'contents', r'info ', r'infomain', r' info main', r'contents main:bin', r'contents main:empty\ncontents main:f', r'contents v1',
 r'contents main^{tree}', r'info main^{commit}', r'info main:d/é h', r'info main extra', r'info  main', r'flush x', r'INFO main', r'info main\nflush\ninfo side\nflush',
 r'info main:link\ncontents main:link', r'info -x', r'info --all', r'contents HEAD~1:f\nnope']
def quote(s): return "printf '" + s.replace('%', '%%') + (r"\n'" if s else "'")
lines = [f'{quote(b)} | $G cat-file --batch-command{o}' for b in batch for o in ('', ' --buffer')]
lines += [f'{quote(b)} | $G cat-file {o}' for b in (r'info main\ncontents main:f', r'info main:link', r'info none', r'flush\ninfo main') for o in (
 "--batch-command='%(objecttype) %(objectsize)'", "--batch-command='%(objectname) [%(rest)]'", "--batch-command='%(nope)'", "--batch-command=", "--batch-command='%(deltabase) %(objectsize:disk)'",
 '--batch-command --follow-symlinks', '--batch-command --unordered', '--batch-command --batch', '--batch --batch-command', '--batch-command --batch-check', '--batch-command --batch-all-objects',
 '--batch-command main', '--batch-command -t', '--batch-command --no-buffer', '--batch-command --use-mailmap', '--batch-command --textconv', '--batch-command --filters', '--no-batch-command', '--buffer --batch-command --no-buffer')]
lines += [r"printf 'info main\0contents main:f\0' | $G cat-file --batch-command -z", r"printf 'info main\0contents main:f\0flush\0' | $G cat-file --batch-command -Z --buffer",
 r"printf 'info main\ncontents main:f\n' | $G cat-file --batch-command -z", r"printf 'info no\0info main:d/x\ny\0' | $G cat-file --batch-command -Z", r"printf 'main\0main:f\0' | $G cat-file --batch -z",
 r"printf 'main\0no\0' | $G cat-file --batch-check -Z", r"printf 'main\0' | $G cat-file --batch-check='%(objecttype)' -z", '$G cat-file -z', '$G cat-file -Z main', '$G cat-file --buffer', '$G cat-file --buffer -t main',
 '$G cat-file --follow-symlinks', r"printf 'main:link\nmain:broken\nmain:none\nmain:f\nmain:link/x\n' | $G cat-file --batch-check --follow-symlinks", r"printf 'info main' | $G cat-file --batch-command",
 r"printf 'info main:f\ninfo main:f\n' | $G -C d cat-file --batch-command", r"printf 'info :f\ninfo ./f\ninfo :./g\n' | $G -C d cat-file --batch-command", r"printf 'info :f\r\n' | $G cat-file --batch-command",
 "$G cat-file --batch-all-objects --batch-check='%(objecttype)' --unordered | sort", '$G cat-file --batch-all-objects', '$G cat-file --textconv main:f', '$G cat-file --filters main:f', '$G cat-file --filters --path=f main']
groups['cat-file'] = lines
groups['describe'] = '''$G describe v1:f
$G describe main:f
$G describe main:again
$G describe main:d/g
$G describe $(git rev-parse main:f)
$G describe $(git rev-parse --short main:s)
$G describe side:s
$G describe --tags main:f
$G describe --all main:f
$G describe --always main:f
$G describe --long main:f
$G describe --exact-match main:f
$G describe --contains main:f
$G describe --contains light main:f
$G describe --abbrev=0 main:f
$G describe --abbrev=12 main:s
$G describe --dirty main:f
$G describe --match 'v*' main:s
$G describe --match nope main:s
$G describe --exclude 'v*' --tags main:s
$G describe --candidates=0 main:f
$G describe --first-parent main:s
$G describe --debug main:f
$G describe main:d
$G describe main^{tree}
$G describe $(git hash-object -w new)
$G describe $(git hash-object -w empty)
git rm -q --cached d/g; $G describe HEAD:d/g
git add empty; $G describe :empty
$G describe main:f v1
$G describe v1:f side:s
$G describe main:nofile
$G describe main:link
git checkout -q light; $G describe main:s
git checkout -q light; $G describe main:f
git checkout -q --orphan z; $G describe main:f
$G describe 'main:d/é h'
$G describe v1
git tag blob main:f; $G describe blob
git tag -d v1 light; $G describe main:f
git tag -d v1 light; $G describe --always main:f'''
wt = 'git worktree add -q ../w side; git worktree add -q --detach ../v; '
groups['worktree'] = [wt + x for x in r'''$G worktree unlock ../w
git worktree lock ../w; $G worktree unlock ../w; $G worktree list
git worktree lock --reason why ../w; $G worktree unlock w
git worktree lock ../w; cd ../w; $G worktree unlock .
git worktree lock ../w; cd ../w; $G worktree unlock ../w; $G worktree list --porcelain
git worktree lock ../w; $G worktree unlock ../w ../v
$G worktree unlock
$G worktree unlock .
$G worktree unlock ../nowhere
$G worktree unlock --nope ../w
$G worktree unlock --end-of-options ../w
git worktree lock ../w; rm -r ../w; $G worktree unlock ../w; $G worktree list
$G worktree lock ../w; $G worktree lock ../w; $G worktree unlock ../w; $G worktree unlock ../w
$G worktree lock --reason 'because é' ../w; $G worktree list --porcelain; $G worktree list -v; $G worktree lock ../w
$G worktree lock --reason; $G worktree lock; $G worktree lock .
$G worktree lock --reason= ../w; $G worktree list -v; $G worktree unlock ../w
$G worktree lock --reason "$(printf 'a\nb')" ../w; $G worktree list --porcelain; $G worktree list -v; $G worktree list --porcelain -z
$G worktree repair
$G worktree repair ../w
$G worktree repair ../w ../v
$G worktree repair ../nowhere
$G worktree repair .
$G worktree repair new
$G worktree repair d
$G worktree repair --nope
mv ../w ../moved; $G worktree repair; $G worktree list
mv ../w ../moved; $G worktree repair ../moved; $G worktree list; git -C ../moved status
mv ../w ../moved; mv ../v ../v2; $G worktree repair ../moved ../v2; $G worktree list
mv ../w ../moved; cd ../moved; $G worktree repair; git worktree list
mv ../w ../moved; cd ../moved; $G worktree repair .; git worktree list
cd ..; mv r main; cd main; $G worktree repair; git -C ../w status; git worktree list
cd ..; mv r main; mv w w2; cd main; $G worktree repair ../w2; git -C ../w2 status; git worktree list
cd ..; mv r main; cd w; $G worktree repair
rm ../w/.git; $G worktree repair; cat ../w/.git
rm ../w/.git; $G worktree repair ../w; git worktree list
echo junk >../w/.git; $G worktree repair; cat ../w/.git
echo junk >../w/.git; $G worktree repair ../w; cat ../w/.git
echo 'gitdir: /none/x' >../w/.git; $G worktree repair; cat ../w/.git
echo 'gitdir: /none/x' >../w/.git; $G worktree repair ../w; cat ../w/.git
echo 'gitdir: /none/w' >../w/.git; rm .git/worktrees/w/gitdir; $G worktree repair ../w; cat ../w/.git .git/worktrees/w/gitdir
rm .git/worktrees/w/gitdir; $G worktree repair; $G worktree repair ../w; $G worktree list
echo /wrong/.git >.git/worktrees/w/gitdir; $G worktree repair; $G worktree repair ../w; $G worktree list
: >.git/worktrees/w/gitdir; $G worktree repair ../w; cat .git/worktrees/w/gitdir
rm ../w/.git; mkdir ../w/.git; $G worktree repair; $G worktree repair ../w
rm -r ../w; $G worktree repair; $G worktree prune -v
rm -r ../w; echo x >../w; $G worktree repair; $G worktree repair ../w
rm -r .git/worktrees/w; $G worktree repair; $G worktree repair ../w; $G worktree list
mv ../w 'a b'; $G worktree repair 'a b'; $G worktree list
mv ../w ../é; $G worktree repair ../é; $G worktree list
mv ../w ../moved; ln -s moved ../l; $G worktree repair ../l; $G worktree list
rm -r ../w; $G worktree list; $G worktree list --porcelain; $G worktree list -v
rm -r ../w; $G worktree prune -n; $G worktree prune; git worktree list
rm -r ../w; $G worktree prune -v --expire now; $G worktree prune --expire=2.weeks.ago -v
git worktree lock ../w; rm -r ../w; $G worktree prune -v; $G worktree remove ../w; $G worktree remove -f -f ../w; $G worktree list
$G worktree move ../w ../m; $G worktree list
$G worktree move ../w d; $G worktree list
$G worktree move ../w new; $G worktree move . ../x; $G worktree move ../w; $G worktree move ../none ../x
git worktree lock --reason why ../w; $G worktree move ../w ../m; $G worktree move -f ../w ../m; $G worktree move -f -f ../w ../m; $G worktree list
git worktree lock ../w; $G worktree move ../w ../m; $G worktree remove ../w; $G worktree remove --force ../w; $G worktree list
rm -r ../w; $G worktree move ../w ../m
cd ../w; $G worktree move ../v ../w/in; $G worktree list
echo dirty >../w/f; $G worktree remove ../w; $G worktree remove --force ../w; $G worktree list
$G worktree remove ../w; $G worktree remove .; $G worktree remove; $G worktree remove ../none; $G worktree list
$G worktree; $G worktree nope; $G worktree list extra
$G worktree list -v --porcelain; $G worktree list -z'''.split('\n')]
# Work trees that were edited, locked, moved or replaced by something else.
risky = r'''echo u >../w/untracked
echo ig >../w/ign; echo ign >.git/info/exclude
echo s >>../w/f; git -C ../w add f
echo s >>../w/f; git -C ../w commit -qam x
rm ../w/f
rm -r ../w; mkdir ../w; echo precious >../w/data
rm -r ../w; mkdir ../w; echo precious >../w/data; git init -q ../w
rm ../w/.git; echo keep >../w/k
rm -r ../w; echo file >../w
rm -r ../w; mkdir ../other; echo keep >../other/k; ln -s other ../w
mv ../w ../gone
mv ../w ../gone; ln -s gone ../w
git -C ../w submodule --quiet add ../far x 2>/dev/null
mkdir ../w/sub; echo k >../w/sub/k
echo k >../ext; ln -s ../ext ../w/lnk
mkdir ../ext; echo k >../ext/k; ln -s ../ext ../w/lnkdir
echo ../v/.git >.git/worktrees/w/gitdir
echo x >>../w/f; touch .git/worktrees/w/index.lock
rm .git/worktrees/w/HEAD
rm .git/worktrees/w/commondir
touch ../w/zz
git worktree lock ../w; echo u >../w/untracked
git -C ../w checkout -q --detach
git -C ../w rm -q --cached f
git -C ../w merge -q --no-commit --no-ff main~1
mkdir ../v/deep; mv ../w ../v/deep/w; git worktree repair ../v/deep/w >/dev/null'''.split('\n')
actions = 'remove ../w;remove -f ../w;move ../w ../n;move ../v ../w;move -f ../v ../w;prune -v;repair ../w;repair;add ../w main~1;add -f ../w main~1'.split(';')
# Not compared: git deletes the files behind a link that replaced a work tree, ngit keeps them.
groups['risky'] = [f'{wt}{p}; $G worktree {a}; git worktree list' for p in risky for a in actions
                   if not (p.endswith('ln -s gone ../w') and a.startswith('remove'))]
far = '''git clone -q --bare . ../far.git; git remote add far ../far.git; git fetch -q far; git -C ../far.git branch late side; '''
groups['remote'] = [far + x for x in '''$G remote show far
$G remote show -n far
$G remote show
$G remote show far far
$G remote -v show far
$G remote show none
$G remote show -n none
$G remote show ../far.git
$G remote show -n ../far.git
$G remote show --nope far
$G remote show --end-of-options far
$G remote show far none
git branch -q -u far/main; $G remote show far
git branch -q -u far/main; $G remote show -n far
git branch -q -u far/main; git branch -q -u far/side side; git config branch.side.rebase true; $G remote show far
git branch -q -u far/main; git config branch.main.rebase merges; $G remote show far
git branch -q -u far/main; git config branch.main.rebase interactive; $G remote show far
git branch -q -u far/main; git config --add branch.main.merge refs/heads/side; $G remote show far
git config branch.gone.remote far; git config branch.gone.merge refs/heads/zz; $G remote show far
git config branch.main.remote far; $G remote show far
git -C ../far.git branch -D side; $G remote show far
git -C ../far.git branch -D side; $G remote show -n far
git -C ../far.git branch -D side; $G remote prune -n far; $G remote prune far; $G remote show far
git -C ../far.git symbolic-ref HEAD refs/heads/side; $G remote show far
git -C ../far.git symbolic-ref HEAD refs/heads/none; $G remote show far
git -C ../far.git update-ref --no-deref HEAD main~1; $G remote show far
git remote set-head far -a; $G remote show far; $G remote show -n far
git remote set-head far side; $G remote show far; $G remote show -n far
echo x >>f; git commit -qam ahead; $G remote show far
echo x >>f; git commit -qam ahead; git push -q far main; git reset -q --hard HEAD~1; $G remote show far
git push -q far -f side:main; $G remote show far
git config remote.far.push refs/heads/main:refs/heads/other; $G remote show far; $G remote show -n far
git config remote.far.push +refs/heads/*:refs/heads/*; $G remote show far; $G remote show -n far
git config remote.far.push :; $G remote show far; $G remote show -n far
git config remote.far.push HEAD; $G remote show far; $G remote show -n far
git config remote.far.push refs/heads/main:refs/heads/new; $G remote show far
git config remote.far.push :refs/heads/side; $G remote show far; $G remote show -n far
git config remote.far.push '+main:x'; $G remote show far
git config push.default nothing; $G remote show far
git config push.default simple; $G remote show far
git config push.default current; $G remote show far
git config remote.far.pushurl ../other.git; $G remote show far; $G remote show -n far
git config remote.far.pushurl a; git config --add remote.far.pushurl b; $G remote show -n far; $G remote -v
git config --add remote.far.url ../second.git; $G remote show -n far; $G remote show far
git config url.../far.git.insteadOf short; git remote set-url far short; $G remote show far
git config remote.far.mirror true; $G remote show far; $G remote show -n far
git config remote.far.mirror fetch; $G remote show -n far
git remote rm far; git remote add --mirror=push far ../far.git; $G remote show far; $G remote show -n far
git remote rm far; git remote add --mirror=fetch far ../far.git; $G remote show far; $G remote show -n far
git config remote.far.fetch refs/heads/main:refs/remotes/far/main; $G remote show far; $G remote show -n far
git config remote.far.fetch refs/heads/main; $G remote show far; $G remote show -n far
git config --unset remote.far.fetch; $G remote show far; $G remote show -n far
git config --add remote.far.fetch ^refs/heads/side; $G remote show far; $G remote show -n far
git config remote.far.fetch +refs/heads/*:refs/other/*; $G remote show far
git remote add two ../far.git; $G remote show; $G remote show far two; $G remote show -n two far
git remote add bad ../nowhere.git; $G remote show bad; $G remote show -n bad; $G remote show bad far
git config remote.nourl.fetch +refs/heads/*:refs/remotes/n/*; $G remote show nourl; $G remote show -n nourl
git init -q --bare ../empty.git; git remote add e ../empty.git; $G remote show e; $G remote show -n e
git -C ../far.git tag extra; git -C ../far.git update-ref refs/notes/x main; $G remote show far
git branch -m main 日本; git branch -q -u far/main; $G remote show far
git checkout -q --detach; $G remote show far
git config remotes.g 'far'; $G remote show g; $G remote update g; $G remote update -p
cd d; $G remote show far
git -C ../far.git config uploadpack.hideRefs refs/heads/side; $G remote show far
git -C ../far.git branch a/very/long/branch/name; $G remote show far
$G remote prune -n far none; $G remote prune; $G remote prune none
$G remote nope; $G remote show -v far; $G remote -v; $G remote'''.split('\n')]
for name in ('end', 'shortlog', 'grep', 'describe'): groups[name] = groups[name].split('\n')
cases = [(g, c) for g in groups if not only or g in only for c in groups[g]]
def snapshot(home):
    out = {}
    for base, _, files in os.walk(home):
        for name in files:
            path = os.path.join(base, name); key = path[len(home):]
            # Objects, index and log lines are compared through git; the rest as bytes.
            if '/objects/' in key or name in ('index', 'FETCH_HEAD', 'commit-graph') or '/hooks/' in key or name == 'description': continue
            if os.path.islink(path): out[key] = os.readlink(path); continue
            with open(path, 'rb') as f: out[key] = f.read().replace(home.encode(), b'TOP')
    for repo in ('r', 'main'):
        if os.path.isdir(f'{home}/{repo}'):
            out['index'] = subprocess.run(['git', 'ls-files', '-s'], cwd=f'{home}/{repo}', env=env, capture_output=True).stdout
            out['refs'] = subprocess.run(['git', 'for-each-ref'], cwd=f'{home}/{repo}', env=env, capture_output=True).stdout
    return out
def run(job):
    number, (_, script) = job; got = []
    for side, prog in enumerate(('git', ngit)):
        home = f'{tmp}/{number}-{side}'; shutil.copytree(top, home, symlinks=True)
        # Copied files have new inodes; a fresh index keeps git and ngit alike.
        subprocess.run(['git', 'status'], cwd=home + '/r', env=env, capture_output=True)
        p = subprocess.run(['sh', '-c', script], cwd=home + '/r', env={**env, 'G': prog}, stdin=subprocess.DEVNULL, capture_output=True, timeout=300)
        result = [p.returncode, *[x.replace(home.encode(), b'TOP') for x in (p.stdout, p.stderr)]]
        got.append((result, snapshot(home))); shutil.rmtree(home)
    return got
passed = failed = lost = 0; counts = {}
with ThreadPoolExecutor(int(os.environ.get('NGIT_JOBS', '4'))) as pool:
    for (group, script), (want, have) in zip(cases, pool.map(run, enumerate(cases))):
        count = counts.setdefault(group, [0, 0]); count[want != have] += 1
        if want == have: passed += 1; continue
        failed += 1; print('FAIL', group + ':', script.replace(wt, '').replace(far, ''))
        for name, a, b in zip(('status', 'stdout', 'stderr'), want[0], have[0]):
            if a != b: print(f'  {name}\n    git  {a!r:.600}\n    ngit {b!r:.600}')
        changed = sorted(k for k in {**want[1], **have[1]} if want[1].get(k) != have[1].get(k))
        if changed: lost += 1; print('  STATE', changed[:6])
shutil.rmtree(tmp)
for group, (good, bad) in counts.items(): print(f'  {group}: {good} passed, {bad} failed')
print(f'inspection-options: {passed} passed, {failed} failed, {lost} with different files, refs or index')
sys.exit(failed != 0)
PY
