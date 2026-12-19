#!/bin/sh
# Compare Git and ngit on format-patch's mail options and format.* settings:
# extra headers, --from, --signoff, --attach, --inline, --signature, the
# subject prefix, file names, --root and --ignore-if-in-upstream.
# NGIT_MAIL_RANDOM sets how many random option combinations are added.
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d "$TMPDIR/fp-mail.XXXXXX") || exit 2
trap 'rm -rf "$out"' 0
python3 - "${NGIT:-$root/bin/ngit}" "$out" "${NGIT_MAIL_RANDOM:-250}" <<'P'
import os, random, re, shlex, shutil, subprocess, sys
from concurrent.futures import ThreadPoolExecutor
ngit, top, extra = sys.argv[1], sys.argv[2], int(sys.argv[3])
env = dict(os.environ, GIT_CONFIG_GLOBAL='/dev/null', GIT_CONFIG_NOSYSTEM='1', LC_ALL='C', HOME=top, GIT_COMMITTER_DATE='1700009999 +0900',
           GIT_COMMITTER_NAME='Committer', GIT_COMMITTER_EMAIL='c@e')
r = top + '/r'; os.makedirs(r); tick = 1700000000
def run(program, *a, data=b'', **k): return subprocess.run([program, *a], cwd=r, env=dict(env, **k), capture_output=True, input=data)
def git(*a, data=b'', author=('A U Thor', 'a@t'), **k):
    global tick
    tick += 60; p = run('git', *a, data=data, GIT_AUTHOR_DATE=f'{tick} +0900', GIT_COMMITTER_DATE=f'{tick} +0900', GIT_AUTHOR_NAME=author[0], GIT_AUTHOR_EMAIL=author[1], **k)
    assert p.returncode == 0, (a, p.stderr); return p.stdout
def write(name, data): open(f'{r}/{name}', 'wb').write(data)
def commit(message, **k): git('add', '-A'); git('commit', '-q', '--allow-empty', '--cleanup=verbatim', '-F', '-', data=message.encode(), **k)
git('init', '-q', '-b', 'main'); write('f', b'1\n'); commit('first\n'); git('tag', 'one')
git('checkout', '-qb', 'up'); write('g', b'g\n'); commit('picked\n'); write('u', b'u\n'); commit('only up\n'); git('checkout', '-q', 'main')
write('f', b'2\nFrom x\n'); commit('second: a change\n\nFrom the body\n>From quoted\nnot From here\n\nSigned-off-by: Other <o@o>\n', author=('J. R. Dots', 'j@d'))
write('g', b'g\n'); commit('picked again\n', author=('Committer', 'c@e'))
commit('empty one\n\nWith a body.\n'); write('f', b'3\n'); commit('J\u00f6 subject\n\n\u00fc body\n', author=('J\u00f6 Name', 'jo@e'))
write('bin', b'\0\1'); commit('a trailer already\n\nText.\n\nAcked-by: X <x@x>\nSigned-off-by: Committer <c@e>\n'); git('tag', 'six')
write('f', b'4\n'); commit('sign not last\n\nSigned-off-by: Committer <c@e>\nAcked-by: X <x@x>\n'); write('f', b'5\n'); commit('trailers only: no\n\nKey: value\nplain text here\n')
write('f', b'6\n'); commit('a long subject that has to be wrapped somewhere because it is far too long for one line\n\nFixes: 1234\n more of it\n')
write('f', b'7\n'); commit('mixed\n\nbody\n\none\ntwo\nSigned-off-by: Other <o@o>\n'); write('f', b'8\n'); commit('empties\n\n\n\n'); git('tag', 'last')
write('../sig', b'-- my sig\nline 2\n'); write('../nosig', b'')
picks = {
 'attach': ['--attach', '--inline', '--attach=XX', '--inline=b-b', '--attach --no-attach', '--inline --attach=Z'],
 'sob': ['-s', '--signoff', '--signoff --no-signoff'], 'zero': ['--zero-commit', '--zero-commit --no-zero-commit'],
 'sig': ['--signature=foo', '--signature=', '--no-signature', '--signature-file=../sig', '--signature-file=../nosig', '--signature=x --signature-file=../sig', '--signature-file=../sig --no-signature', "--signature 'two\nlines\n'"],
 'head': ['--to=a@b', '--to=a@b --to "B <b@b>" --cc=c@c', '--cc c@c --no-cc --to=q@q', '--add-header="X-A: 1"', '--add-header "to: t@t" --add-header="X-B: 2" --add-header="CC: u@u" --to=v@v', '--to=x --no-add-header', '--to=x --no-to'],
 'from': ['--from', '--from="Some One <s@o>"', '--from="J. R. Dots <j@d>"', '--from --no-from', '--from="J\u00f6 <jo@e>"', '--from --force-in-body-from', '--force-in-body-from', '--from="<only@mail>"'],
 'prefix': ['--subject-prefix=ZZ', '--subject-prefix=', '--rfc', '--rfc=WIP', '--rfc=-(note)', '--rfc --no-rfc', '--rfc= ', '-v2', '-v 3', '--reroll-count=1rc/2', '-v4 --rfc --subject-prefix="A B"', '-v2 --no-reroll-count'],
 'enc': ['--encode-email-headers', '--no-encode-email-headers'], 'num': ['-n', '-N', '-k', '--start-number=7', '--start-number=99999'],
 'cover': ['--cover-letter'], 'base': ['--base=one'], 'thread': ['--in-reply-to=abc', '--thread', '--thread=deep --in-reply-to=q'],
 'diff': ['--stat', '-p', '--no-stat', '--numstat', '--summary', '--shortstat --summary', '--dirstat=files,0', '--no-binary', '-R', '--notes', '--color', '--line-prefix=@', '--always'],
 'file': ['--suffix=.txt', '--suffix=', '--numbered-files', '--filename-max-length=12', '--filename-max-length=0', '--filename-max-length=30 --suffix=.t'],
 'quiet': ['-q', '--quiet', '--no-progress', '--progress'],
 'config': ['format.signoff=true', 'format.signoff', 'format.attach', 'format.attach=QQ', 'format.attach=', 'format.signature=cfg', 'format.signature=', 'format.signatureFile=../sig', 'format.to=t1', 'format.cc=c1', 'format.headers="X-C: 1"', 'format.from=true', 'format.from=false',
            'format.from="Cfg <c@f>"', 'format.forceInBodyFrom=true', 'format.subjectPrefix=CP', 'format.numbered=true', 'format.numbered=false', 'format.numbered=auto', 'format.suffix=.cfg', 'format.encodeEmailHeaders=false', 'format.mboxrd=true', 'format.noprefix=true', 'format.noprefix=false', 'format.filenameMaxLength=15', 'diff.noprefix=true'],
}
ranges = ['one..last', '-1 last', '-2 six', '--root six', '-1 one', 'six', '-3 six~2']
cases = []
def add(config, options, dest): cases.append((' '.join('-c ' + c for c in config), ' '.join(options), dest))
for key, values in picks.items():
    for v in values:
        for dest in ('--stdout', '-o DIR'):
            if key == 'config': add([v], [ranges[0]], dest)
            else: add([], [v, ranges[0]], dest)
for v in ['--root', '--root HEAD', '--ignore-if-in-upstream up..main', '--ignore-if-in-upstream up', '--ignore-if-in-upstream up...main', '--ignore-if-in-upstream -2', '--ignore-if-in-upstream HEAD', '--ignore-if-in-upstream main..main', '--ignore-if-in-upstream up main', '--ignore-if-in-upstream --cover-letter up..main', '--ignore-if-in-upstream main..up', '--ignore-if-in-upstream ^up main', '--ignore-if-in-upstream --no-ignore-if-in-upstream up..main', '--ignore-if-in-upstream',
          '-k --rfc -1', '-k --subject-prefix=x -1', '-k -n -1', '--from=Bad -1', '--signature-file=nope -1', '--to', '--signoff=x -1', '--no-signoff=x -1', '--filename-max-length=x -1', '-sk -1', '-sv5 -2', '-qs -1', '-sn -1', 'HEAD..HEAD --signature-file=nope']:
    for dest in ('--stdout', '-o DIR'): add([], [v], dest)
for c in ['format.numbered=true', 'format.subjectPrefix=x']: add([c], ['-k -2'], '--stdout')
add(['format.outputDirectory=DIR'], ['-2'], ''); add(['format.outputDirectory=DIR'], ['-2'], '--stdout'); add(['format.to=a', 'format.cc=b'], ['--no-to --to=z -1'], '--stdout'); add(['format.to=a', 'format.headers=X:1'], ['--no-add-header -1'], '--stdout')
add(['format.from=0'], ['-2'], '--stdout'); add(['format.suffix=.a', 'format.suffix=.b'], ['-2'], '-o DIR'); add(['format.headers'], ['-1'], '--stdout'); add(['format.to'], ['-1'], '--stdout')
rnd = random.Random(7)
for _ in range(extra):
    keys = rnd.sample([k for k in picks if k != 'config'], rnd.randint(2, 5)); config = rnd.sample(picks['config'], rnd.choice([0, 0, 1, 2]))
    options = [rnd.choice(picks[k]) for k in keys] + [rnd.choice(ranges)]
    if '--cover-letter' in options and any(x in options for x in ('--line-prefix=@', '--notes')): continue
    # Names cut until they are equal make Git write two mails to one file.
    if any(x.startswith(('-v', '--reroll')) for x in options) and any('max' in x.lower() for x in options + config): continue
    add(config, options, rnd.choice(['--stdout', '-o DIR']))
def clean(data): return re.sub(rb'\.\d+\.git\.', b'.T.git.', data)
def result(program, case, n):
    d = f'{top}/{n}'; argv = shlex.split(' '.join([case[0], 'format-patch', case[2], case[1]]).replace('DIR', '../' + str(n)))
    p = run(program, *argv); files = {}
    if os.path.isdir(d):
        files = {f: clean(open(f'{d}/{f}', 'rb').read()) for f in sorted(os.listdir(d))}; shutil.rmtree(d)
    name = str(n).encode()
    return p.returncode, clean(p.stdout).replace(name, b'D'), p.stderr.replace(name, b'D'), files
def compare(i):
    a, b = result('git', cases[i], f'g{i}x'), result(ngit, cases[i], f'n{i}x')
    return None if a == b else (a, b)
with ThreadPoolExecutor(len(os.sched_getaffinity(0))) as pool: found = list(pool.map(compare, range(len(cases))))
bad = 0
for case, pair in zip(cases, found):
    if pair:
        bad += 1; g, n = pair; print('FAIL', *case, g[0], n[0])
        x, y = [b'\n'.join([p[1], p[2]] + [k.encode() + b'\n' + v for k, v in p[3].items()]).split(b'\n') for p in pair]
        at = next((i for i, (p, q) in enumerate(zip(x, y)) if p != q), min(len(x), len(y)))
        print('    git ', x[max(0, at - 1):at + 2], '\n    ngit', y[max(0, at - 1):at + 2])
print(f'format-patch-mail: {len(cases) - bad} passed, {bad} failed'); sys.exit(bad != 0)
P
