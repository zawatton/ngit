#!/bin/sh
# log -R and show -R, and the settings color.diff.<slot>,
# color.decorate.<slot>, diff.wsErrorHighlight, core.whitespace and the
# whitespace attribute in colored output: byte for byte as in Git.
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d "$TMPDIR/reverse-colors.XXXXXX") || exit 2
trap 'rm -rf "$out"' 0
python3 - "${NGIT:-$root/bin/ngit}" "$out" <<'P'
import os, shlex, subprocess, sys
from concurrent.futures import ThreadPoolExecutor
ngit, top = sys.argv[1:]
env = dict(os.environ, GIT_CONFIG_GLOBAL='/dev/null', GIT_CONFIG_NOSYSTEM='1', LC_ALL='C', HOME=top,
           GIT_AUTHOR_DATE='1700000000 +0000', GIT_COMMITTER_DATE='1700000000 +0000')
r = top + '/r'; os.mkdir(r)
def run(program, *a): return subprocess.run([program, *a], cwd=r, env=env, capture_output=True, stdin=subprocess.DEVNULL)
def git(*a): assert run('git', *a).returncode == 0, a
def put(name, text): open(f'{r}/{name}', 'w', newline='').write(text)
git('init', '-q', '-b', 'main'); git('config', 'user.name', 't'); git('config', 'user.email', 't@e')
body = ''.join(f'line number {i} of the file\n' for i in range(12))
put('a.c', 'int f(void)\n{\n a\n b\n c\n d\n e\n f\n}\n'); put('b', body); put('bin', '\0\1'); put('gone', 'x\n'); put('w.txt', 'x\n')
git('add', '.'); git('commit', '-qm', 'one')
put('a.c', 'int f(void)\n{\n a\n b\n c\n d\n E  \n  \tf\n\tx  y\r\n         nine\n\t \t both \n}\n\n\n')
git('mv', 'b', 'c'); put('c', body + 'tail\n'); put('bin', '\0\2\3'); put('new', 'n\n'); put('sp ace', 'q\n'); git('rm', '-q', 'gone')
put('w.txt', 'x\nend \n\ttab\n          ten\r\n\n'); os.chmod(r + '/a.c', 0o755); git('add', '.'); git('commit', '-qm', 'two')
git('checkout', '-q', '-b', 'side', 'HEAD~1'); put('a.c', 'int f(void)\n{\n a\n side\n c\n d\n e\n f\n}\n'); put('s', 's\n'); git('add', '.'); git('commit', '-qm', 'side')
git('checkout', '-q', 'main'); run('git', 'merge', '-q', 'side'); put('a.c', 'int f(void)\n{\n a\n res\r\n c\n d\n E\n}\n'); git('add', '.'); git('commit', '-qm', 'merge')
# moved blocks
put('m1', body + 'alpha beta gamma delta epsilon\nzeta eta theta iota kappa lambda\n  indented words are here too \n'); put('m2', 'two\n'); git('add', '.'); git('commit', '-qm', 'moves')
put('m1', body.replace('number 3', 'changed 3')); put('m2', 'two\nalpha beta gamma delta epsilon\nzeta eta theta iota kappa lambda\n  indented words are here too \n'); git('add', '.'); git('commit', '-qm', 'moved')
git('tag', '-am', 'tag text', 'v1'); git('update-ref', 'refs/remotes/o/main', 'HEAD~1')
git('checkout', '-q', 'side'); git('checkout', '-q', 'main')
put('a.c', 'int f(void)\n{\n a \n res\n  \tc\n d\n E\n}\n\n')

cases = []
def grid(configs, commands):
    for c in configs:
        for command in commands: cases.append(shlex.split(c) + shlex.split(command))
R = ['', '-p', '-c', '--cc', '-m -p', '--stat', '--stat -p', '--shortstat', '--numstat', '--summary', '--raw', '--name-status',
     '--name-only', '--raw -z', '--name-status -z', '-p --root', '-p -M10%', '-p -C --find-copies-harder', '-p --no-renames', '-p -B', '--raw -B',
     '--raw -m', '--raw -c', '--name-status --cc', '--stat -c', '-p --first-parent', '--diff-filter=A --name-status', '--diff-filter=D --raw',
     '-Sside --raw', '-Gside -p', '--oneline -p', '--graph -p', '--graph --stat', '-p --color', '-p --color-moved --color', '-p --word-diff',
     '-p --src-prefix=x/ --dst-prefix=y/', '-p --no-prefix', '-p -U0', '-p -w', '-p -- a.c', '--name-status -- c b', '--follow --name-status -- c',
     '--follow -p -- c', '--follow --stat -- a.c', '--dirstat=files,0', '-p --full-index', '-p -D', '-p -W', '--check', '--reverse --raw',
     '-p -- new gone', '--patch-with-raw', '--compact-summary', '-p --line-prefix=">"', '-p --output-indicator-new=n', '-s', '--color --stat']
grid([''], ['log -R --format=%s ' + o for o in R] + ['log -R', 'log -pR -2', 'log -Rp -1', 'log -R -R -p -2', 'log -p -R side..main'])
grid([''], ['log --follow --format=%s -- a.c', 'log --follow --stat -- a.c', 'log --follow --first-parent --raw -- a.c', 'diff -D HEAD~5 HEAD', 'diff -R -D HEAD~5 HEAD', 'diff -D HEAD side', 'diff -R -D side HEAD', 'diff --no-index -D bin /dev/null'])
grid([''], ['show -R ' + o for o in ['', 'HEAD~2', '-m HEAD~2', '-c HEAD~2', 'HEAD~3', 'HEAD~4', 'v1', '--stat --summary HEAD~3', 'HEAD:c', '--raw HEAD~2', '--color HEAD~3', '-Rp', '-s', '--name-status side', '--format=%h side HEAD~3']])
full = "-c color.diff.old=blue -c color.diff.new='bold 208 black' -c color.diff.context=yellow -c color.diff.func='cyan ul' -c color.diff.meta=reverse -c color.diff.frag='#0a3 white' -c color.diff.commit=magenta -c color.diff.whitespace='blue reverse'"
shows = ['diff --color', 'diff --color HEAD~5 HEAD', 'diff --color -R HEAD~5 HEAD', 'diff --color --cached HEAD~2', 'diff --color --stat --summary HEAD~5',
         'diff --color --word-diff HEAD~5', 'diff --color --word-diff=color HEAD~5', 'diff --color --word-diff=porcelain HEAD~5',
         'diff --color --color-moved HEAD~2 HEAD', 'diff --color --color-moved=plain -R HEAD~2 HEAD', 'diff --color --color-moved=dimmed-zebra HEAD~1',
         'diff --color --check HEAD~5 HEAD~2', 'diff --check HEAD~5 HEAD~2', 'diff --color --no-index m1 m2', 'diff --color --no-index --check m2 w.txt', 'diff --color --ws-error-highlight=all HEAD~5',
         'diff --color --ws-error-highlight=old HEAD~5', 'diff --color --ws-error-highlight=none HEAD~5', 'diff --color -U0 HEAD~5',
         'log --color -p', 'log --color --cc', 'log --color -c -p -R', 'log --color --graph -p --color-moved', 'log --color --oneline --decorate', 'log --color --stat --check',
         "log --color --format='%C(auto)%h%d %H %s'", 'show --color v1', 'show --color HEAD^{tree}', 'show --color HEAD~2', 'format-patch --stdout --color -2', 'format-patch --stdout --color --color-moved -1']
settings = ['', full, '-c color.diff.old=normal -c color.diff.new=', '-c color.diff.whitespace=', '-c diff.color.new=red -c color.diff.plain=dim -c color.diff.context=cyan',
            '-c color.diff.context=cyan -c color.diff.plain=dim', '-c diff.wsErrorHighlight=all', '-c diff.wsErrorHighlight=old,context', '-c diff.wsErrorHighlight=none',
            '-c diff.wsErrorHighlight=all,default', '-c core.whitespace=tab-in-indent,cr-at-eol,-blank-at-eof', '-c core.whitespace=-trailing-space,indent-with-non-tab,tabwidth=4',
            '-c core.whitespace=-space-before-tab,cr-at-eol -c diff.wsErrorHighlight=all',
            '-c color.diff.oldMoved=cyan -c color.diff.newMoved=normal -c color.diff.newMovedDimmed=red -c color.diff.old=normal -c color.diff.oldMovedAlternative=white',
            '-c color.decorate.HEAD=red -c color.decorate.tag= -c color.decorate.branch=blue -c color.decorate.remoteBranch=bold']
grid(settings, shows)
bad = ['color.diff.new=foo', 'color.diff.new', 'color.diff.bogus=foo', 'diff.color.old=red green blue', 'diff.wsErrorHighlight=foo', 'diff.wsErrorHighlight=new,,old',
       'diff.wsErrorHighlight=new,', 'diff.wsErrorHighlight=', 'diff.wsErrorHighlight', 'color.decorate.HEAD=zz', 'color.decorate.bogus=zz', 'color.diff.oldMoved=zz', 'color.diff.boldish=zz', 'color.diff.oldBold=zz']
for c in bad:
    for command in ['diff HEAD~1 HEAD', 'log -1', 'show -s --format=%h', 'diff --color HEAD~1', 'format-patch --stdout -1']: cases.append(['-c', c, *command.split()])
for v in ['new,bad', 'new,,old', 'new,', ',', 'ALL', 'newold', 'none,old', 'default,context', '']: cases.append(['diff', '--color', '--ws-error-highlight=' + v, 'HEAD~5'])
for v in ['red', 'RED', 'Bold red', 'bold red', 'red bold blue ul', 'no-bold red', 'nobold nodim', 'noul noreverse', 'normal red', '-1 4', 'default', 'default default', 'brightred', 'brightred brightblue',
          '0', '7 8', '15 16', '255', '256', '-2', '+3', '#fff', '#FFaa00 #123456', '#ffff', 'reset', 'reset red', 'red reset bold', 'RESET', 'bold bold', 'strike italic blink', 'red green blue', 'normal normal red', '  red  ', 'red\tblue', 'ulx', 'no', 'brightnormal', 'bright', '1.5']:
    cases.append(['-c', 'color.diff.new=' + v, 'diff', '--color', 'HEAD~1', 'HEAD', '--', 'm2'])

def compare(case):
    a, b = run('git', *case), run(ngit, *case)
    return None if (a.returncode, a.stdout, a.stderr) == (b.returncode, b.stdout, b.stderr) else (a, b)
def grade(label):
    with ThreadPoolExecutor(len(os.sched_getaffinity(0))) as pool: found = list(pool.map(compare, cases))
    bad = 0
    for case, pair in zip(cases, found):
        if pair:
            bad += 1; a, b = pair
            print('FAIL', label, shlex.join(case), a.returncode, b.returncode)
            x, y = (a.stdout + a.stderr).split(b'\n'), (b.stdout + b.stderr).split(b'\n')
            at = next((i for i, (p, q) in enumerate(zip(x, y)) if p != q), min(len(x), len(y)))
            print('    git ', x[at:at + 2], '\n    ngit', y[at:at + 2])
    return len(cases) - bad, bad
good, failed = grade('')
# The whitespace attribute, and errors located in a config file.
put('.gitattributes', 'a.c whitespace=tab-in-indent,-blank-at-eol\nw.txt whitespace\nm2 -whitespace\nnew !whitespace\n')
with open(r + '/.git/config', 'a') as f: f.write('[color "diff"]\n\told = cyan\n')
cases = []; grid(settings[:2] + settings[6:7] + settings[10:12], shows)
g, b = grade('attributes'); good += g; failed += b
for text in ('[color "diff"]\n\tmeta = zz\n', '[diff]\n\twsErrorHighlight = zz\n'):
    keep = open(r + '/.git/config').read(); open(r + '/.git/config', 'a').write(text)
    cases = [['diff'], ['log', '-1'], ['show', '-s']]; g, b = grade('config file'); good += g; failed += b
    open(r + '/.git/config', 'w').write(keep)
print(f'diff-reverse-colors: {good} passed, {failed} failed'); sys.exit(failed != 0)
P
