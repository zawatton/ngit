#!/bin/sh
# Compare what git apply and ngit apply print, and leave behind, for every mix
# of a few patches with the options that change the messages.
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d "$TMPDIR/apply-msg.XXXXXX") || exit 2
trap 'rm -rf "$out"' 0
python3 - "${NGIT:-$root/bin/ngit}" "$out" <<'P'
import itertools, os, shutil, subprocess, sys
from concurrent.futures import ThreadPoolExecutor
ngit, top = sys.argv[1:]
env = dict(os.environ, GIT_CONFIG_GLOBAL='/dev/null', GIT_CONFIG_NOSYSTEM='1', LC_ALL='C', HOME=top,
           GIT_AUTHOR_NAME='A', GIT_AUTHOR_EMAIL='a@x', GIT_COMMITTER_NAME='C', GIT_COMMITTER_EMAIL='c@x')
r = top + '/r'; os.makedirs(r + '/d')
def git(*a): return subprocess.run(['git', *a], cwd=r, env=env, capture_output=True, check=True).stdout
def write(name, text): open(f'{r}/{name}', 'w').write(text)
def lines(**new): return ''.join(new.get(f'l{i}', f'line {i}') + '\n' for i in range(1, 41))
git('init', '-q', '-b', 'main'); write('f', lines()); write('d/g', lines()); write('h', 'h\n' * 9); git('add', '-A'); git('commit', '-qm', 'base')
write('f', lines(l5='five  ', l20='twenty', l35='\t35 \t')); write('d/g', lines(l9='nine')); git('mv', 'h', 'moved'); write('new', 'n \n\n\n')
git('add', '-A'); git('commit', '-qm', 'change')
patches = {'all': git('diff', 'HEAD~', 'HEAD'), 'plain': git('diff', 'HEAD~', 'HEAD', '--', 'd'), 'space': git('diff', 'HEAD~', 'HEAD', '--', 'f', 'new')}
patches['cut'] = patches['space'][:-12]; patches['back'] = git('diff', 'HEAD', 'HEAD~')
for name, data in patches.items(): open(f'{top}/{name}', 'wb').write(data)
git('reset', '-q', '--hard', 'HEAD~'); shutil.copytree(r, top + '/same')
write('f', 'extra\n' + lines(l21='changed')); write('d/g', 'a\nb\n' + lines()); git('commit', '-qam', 'moved')
what = [[], ['--check'], ['--stat'], ['--numstat', '--check'], ['--stat', '--apply'], ['--cached'], ['--index'], ['-3'], ['--reject'], ['--build-fake-ancestor=FAKE'], ['--summary', '--build-fake-ancestor=FAKE']]
space = [[], ['--whitespace=nowarn'], ['--whitespace=warn'], ['--whitespace=fix'], ['--whitespace=error'], ['--whitespace=error-all']]
more = [[], ['-v'], ['-q'], ['--exclude=f'], ['--include=d/*', '-v'], ['-R', '-v']]
cases = [(tree, p, a + b + c) for tree, p, a, b, c in itertools.product(('same', 'r'), patches, what, space, more)]
step = int(os.environ.get('NGIT_APPLY_STEP', '7')); cases = cases[int(os.environ.get('NGIT_APPLY_START', '0')) % step::step]
def run(tool, case, n, who):
    d = f'{top}/w{n}{who}'; shutil.copytree(f'{top}/{case[0]}', d)
    subprocess.run(['git', 'update-index', '-q', '--refresh'], cwd=d, env=env)
    p = subprocess.run([tool, 'apply', *[x.replace('FAKE', '.git/fake') for x in case[2]], '../' + case[1]], cwd=d, env=env, capture_output=True, timeout=120)
    show = lambda *a, **k: subprocess.run(['git', *a], cwd=d, env=dict(env, **k), capture_output=True).stdout
    state = [show('ls-files', '-s'), show('ls-files', '-s', GIT_INDEX_FILE='.git/fake') if os.path.exists(d + '/.git/fake') else None]
    for base, dirs, files in os.walk(d):
        dirs[:] = sorted(x for x in dirs if x != '.git')
        state += [(os.path.relpath(f'{base}/{f}', d), open(f'{base}/{f}', 'rb').read()) for f in sorted(files)]
    shutil.rmtree(d); return p.returncode, p.stdout, p.stderr, state
def one(item):
    n, case = item; return case, run('git', case, n, 'g'), run(ngit, case, n, 'n')
good = bad = refused = 0
with ThreadPoolExecutor(len(os.sched_getaffinity(0))) as pool:
    for case, want, got in pool.map(one, enumerate(cases)):
        if want == got: good += 1
        elif b'ngit: ' in got[2]: refused += 1; print('refused', case, got[2][:150])
        else:
            bad += 1; print('FAIL', *case)
            for name, a, b in zip(('rc', 'out', 'err', 'state'), want, got):
                if a != b: print('   ', name, '\n      git ', repr(a)[:900], '\n      ngit', repr(b)[:900])
print(f'apply-messages: {good} passed, {refused} refused, {bad} failed')
sys.exit(bad > 0 or good < 100)
P
