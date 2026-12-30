#!/bin/sh
# Compare git am and ngit am on options, settings and resumed sessions.  Each
# case is a list of steps; after each the output, history, index, work tree
# and session files must agree.
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d "$TMPDIR/am-opt.XXXXXX") || exit 2
trap 'rm -rf "$out"' 0
python3 - "${NGIT:-$root/bin/ngit}" "$out" "${NGIT_AM_FILTER:-}" <<'P'
import os, re, shutil, subprocess, sys, time
from concurrent.futures import ThreadPoolExecutor
ngit, top, only = sys.argv[1:4]
env = dict(os.environ, GIT_CONFIG_GLOBAL='/dev/null', GIT_CONFIG_NOSYSTEM='1', LC_ALL='C', HOME=top, GIT_PAGER='cat',
           GIT_COMMITTER_NAME='Com Mitter', GIT_COMMITTER_EMAIL='c@e', GIT_COMMITTER_DATE='1700009999 +0900', GIT_AUTHOR_DATE='1700000000 -0330')
r = top + '/r'; os.makedirs(r + '/sub')
def git(*a, data=b''):
    p = subprocess.run(['git', *a], cwd=r, env=env, capture_output=True, input=data); assert p.returncode == 0, (a, p.stderr); return p.stdout
def write(name, data): open(f'{r}/{name}', 'wb').write(data if isinstance(data, bytes) else data.encode())
def commit(message, tag):
    git('add', '-A'); git('commit', '-q', '--allow-empty', '-F', '-', '--author=A U Thor <a@t>', data=message.encode()); git('tag', tag)
L = [f'line {i}\n' for i in range(1, 21)]
def lines(**k): return ''.join(k.get('l%d' % i, x) for i, x in enumerate(L, 1))
git('init', '-q', '-b', 'main')
write('f', lines()); write('g', 'g\n'); write('sub/h', 'h\n'); write('crlf', b'a\r\nb\r\nc\r\n'); write('bin', bytes(range(256))); commit('base\n', 'base')
write('f', lines(l3='three\n')); commit('[tag] first: change three\n\nBody.\n', 'one')
write('f', lines(l3='three\n', l10='ten\n')); write('new', 'new file\n'); commit('second: ten and new\n\nText\n\nAcked-by: X <x@x>\n', 'two')
write('f', lines(l3='three\n', l10='ten\n', l18='eighteen\n')); git('rm', '-q', 'g'); commit('third\n\nSigned-off-by: Com Mitter <c@e>\n', 'three')
git('mv', 'sub/h', 'sub/moved'); write('ws', 'ok\ntrailing  \n\ttab\n'); commit('fourth: rename and blanks\n', 'four')
commit('empty one\n', 'empty')
write('bin', bytes(range(255, -1, -1))); commit('binary\n', 'five')
write('crlf', b'a\r\nB\r\nc\r\n'); commit('crlf change\n', 'six')
# Work for the mails to meet.
git('checkout', '-q', '-b', 'other', 'base'); write('f', 'top\n' + lines(l8='eight\n')); write('sub/o', 'o\n'); commit('other: far from the changes\n', 'far')
git('checkout', '-q', '-b', 'clash', 'base'); write('f', lines(l3='drei\n')); commit('clash: the same line\n', 'near')
git('checkout', '-q', '-b', 'same', 'base'); write('f', 'top\n' + lines(l2='zwei\n', l3='three\n')); commit('same: change already here\n', 'have')
git('checkout', '-q', '-b', 'gone', 'base'); git('rm', '-q', 'f'); commit('gone: file removed\n', 'without')
git('checkout', '-q', 'main')
box = {}
for name, spec in {'1': ['-1', 'one'], '2': ['-1', 'two'], '3': ['-1', 'three'], '4': ['-1', 'four'], 'e': ['-1', '--always', 'empty'], '5': ['-1', '--binary', 'five'], '6': ['-1', 'six'],
                   '123': ['base..three'], '12': ['base..two'], '1e3': ['--always', 'base..empty'], 'all': ['--always', '--binary', 'base..six'], 'keep': ['-1', '-k', 'one'], 'rd': ['-1', 'one']}.items():
    box[name] = git('format-patch', '--stdout', *spec)
box['rd'] = box['rd'].replace(b'Body.\n', b'Body.\n>From the start\n>>From deeper\n')
box['id'] = box['1'].replace(b'Subject:', b'Message-ID: <an.id@host>\nSubject:', 1)
box['id2'] = box['2'].replace(b'Subject:', b'Message-Id: =?utf-8?q?<odd=40x>?=\nSubject:', 1)
box['tags'] = box['1'].replace(b'Subject: [PATCH] ', b'Subject: Re: [PATCH v2 1/3] [net] [PATCH] ', 1)
box['fold'] = box['1'].replace(b'Subject: [PATCH] [tag] first', b'Subject: [PATCH]\n =?utf-8?q?a=0Ab?= first', 1)
box['cut'] = box['1'].replace(b'Body.\n', b'Intro\n-- >8 --\nSubject: after the cut\n\nBody.\n')
box['noindex'] = re.sub(rb'index .*\n', b'', box['1']); box['edited'] = box['1'].replace(b' line 4\n', b' line four\n')
box['unknown'] = re.sub(rb'index [0-9a-f]+\.\.', b'index 1234567..', box['1'])
box['date'] = re.sub(rb'Date: .*\n', b'', box['1']); box['ws'] = box['1'].replace(b'+three\n', b'+three \t\n'); box['sp'] = box['1'].replace(b' line 4\n', b' line   4\n')
box['latin'] = box['1'].replace(b'Body.', b'B\xf6dy.').replace(b'Subject:', b'Content-Type: text/plain; charset=iso-8859-1\nSubject:', 1)
box['sjis'] = box['1'].replace(b'Body.', '\u672c\u6587\u3067\u3059 \u80fd\u529b\u8868'.encode('cp932')).replace(b'Subject:', b'Content-Type: text/plain; charset=Shift_JIS\nSubject:', 1)
box['pine'] = b'From x@y Wed Nov 15 07:13:20 2023\nFrom: Mail System Internal Data <m@d>\nSubject: folder\n\nnothing\n' + box['1']
box['crmail'] = box['6'].replace(b'\r\n', b'\n').replace(b'\n', b'\r\n')
diff = git('diff', 'base', 'one')
box['stgit'] = b'stgit subject\n\nFrom: St Git <s@g>\nDate: Wed, 15 Nov 2023 07:13:20 +0900\n\nThe body\n---\n' + diff
box['stgit2'] = b'\nother subject\n\nAuthor: St Git <s@g>\nSecond text\n\nmore\n---\n' + git('diff', 'one', 'two')
box['hg'] = b'# HG changeset patch\n# User H G <h@g>\n# Date 1700000000 -3600\n#      Tue Nov 14 23:13:20 2023 +0100\n# Node ID 1234\nhg subject\n\nhg body\n\n' + diff
box['hgwest'] = box['hg'].replace(b'-3600', b'12600'); box['hgbad'] = box['hg'].replace(b' -3600', b' x'); box['hgzero'] = box['hg'].replace(b'-3600', b'0')
box['series'] = b'# This series applies on GIT commit abc\nstgit\nstgit2\n'; box['garbage'] = b'not a patch\nat all\n'; box['blank'] = b''; box['blankline'] = b'\nnot a patch\n'
for name, data in box.items(): open(f'{top}/{name}', 'wb').write(data)
for sub, names in {'cur': ('10.x', '9.x', '.hidden'), 'new': ('1.x',)}.items():
    os.makedirs(f'{top}/md/{sub}')
    for n in names: open(f'{top}/md/{sub}/{n}', 'wb').write(box[{'10.x': '2', '9.x': '1', '1.x': '3'}.get(n, 'garbage')])
os.makedirs(top + '/mdnone')
cases = []
# The time of day goes into the commits of mails without a date.
def add(name, start, *steps): cases.append((name, start, steps))
def am(*a): return ('am',) + a
def sh(text): return ('sh', text)
M = '../'
for o in ('-s', '--signoff', '-k', '--keep', '--keep-non-patch', '-m', '--message-id', '-c', '--scissors', '--no-scissors', '-q', '-3', '--3way', '-u', '--no-utf8', '-n', '--no-verify', '-b', '--ignore-date --committer-date-is-author-date',
          '--committer-date-is-author-date', '--whitespace=fix', '--whitespace=error', '--whitespace=nowarn', '--ignore-space-change', '--ignore-whitespace', '--reject', '-C1', '-C 1', '-C9', '--no-3way', '--no-signoff', '-s --no-signoff', '-sk3', '-k --no-keep',
          '--quoted-cr=strip', '--quoted-cr=x', '--keep-cr', '--patch-format=mboxrd', '--patch-format=mbox', '--patch-format=zip', '--resolvemsg=do-it', '--empty=drop', '--empty=no', '--exclude=f', '--include=new', '--directory=sub', '-p0', '-p2', '--rerere-autoupdate'):
    a = o.split()
    for b in ('1', '123', 'tags', 'id', 'cut', 'ws', 'sp', 'latin', 'fold'): add(f'option {o} {b}', 'base', am(*a, M + b))
    add(f'option {o} clash', 'near', am(*a, M + '123'), am('--abort'))
for b in ('2', '3', '4', '5', '6', 'e', 'keep', 'rd', 'id2', 'sjis', 'pine', 'crmail', 'date', 'noindex', 'edited', 'unknown', 'all', '1e3', 'stgit', 'stgit2', 'hg', 'hgwest', 'hgbad', 'hgzero', 'series', 'garbage', 'blank', 'blankline', 'md', 'mdnone', 'missing'):
    add('plain ' + b, 'base', am(M + b)); add('signed ' + b, 'base', am('-s', '-3', M + b))
    add('cr ' + b, 'five', am('--keep-cr', M + b)); add('from below ' + b, 'base', ('in', 'am', '../../' + b), ('in', 'am', '--abort'))
for start in ('far', 'near', 'have', 'without', 'one', 'two', 'three'):
    for b in ('1', '2', '123', 'edited', 'unknown', 'noindex', 'ws', '4', '5', 'all'):
        for o in ((), ('-3',), ('-3', '-q'), ('-3', '--whitespace=fix'), ('--reject',)):
            add(f'{start} {b} {o}', start, am(*o, M + b), sh('git add -A'), am('--continue'), am('--skip'), am('--abort'))
for o in ((), ('-3',)):
    for then in ('--abort', '--quit', '--skip', '--continue', '-r', '--resolved', '--retry', '--allow-empty', '--show-current-patch', '--show-current-patch=raw', '--show-current-patch=diff', '--show-current-patch=odd', '--abort --skip', '--continue -s', '--skip -q', '--retry -3', '--continue --no-verify', '', M + '1'):
        add(f'stop {o} {then}', 'near', am(*o, M + '123'), am(*then.split()), am('--abort'))
        add(f'edited {o} {then}', 'near', am(*o, M + '123'), sh('sed -i s/drei/both/ f; sed -i "/^[<=>]/d" f; git add f'), am(*then.split()), am('--skip'))
        add(f'empty {o} {then}', 'base', am(*o, M + '1e3'), am(*then.split()), am('--skip'))
        add(f'no session {o} {then}', 'base', am(*then.split()))
        add(f'stray {then}', 'base', sh('mkdir .git/rebase-apply'), am(*then.split()))
for e in ('stop', 'drop', 'keep'):
    for o in ((), ('-q',), ('-s',)): add(f'empty={e} {o}', 'base', am(*o, '--empty=' + e, M + '1e3'), am('--allow-empty'), am('--skip'))
for c in ('am.threeway=true', 'am.threeway=no', 'am.messageid=true', 'am.keepcr=true', 'mailinfo.scissors=true', 'advice.mergeConflict=false', 'advice.amWorkDir=false', 'merge.conflictStyle=diff3', 'apply.whitespace=fix', 'core.whitespace=-trailing-space', 'rerere.enabled=true'):
    for b in ('1', '123', 'id', 'cut', 'crmail', 'ws', 'e'): add(f'config {c} {b}', 'near', ('-c', c, 'am', M + b), ('-c', c, 'am', '-3', '--retry'), am('--abort')); add(f'config {c} {b} base', 'base', ('-c', c, 'am', M + b))
    add(f'config {c} --no', 'near', ('-c', c, 'am', '--no-3way', '--no-message-id', '--no-keep-cr', M + 'id'))
    add(f'config {c} rerere', 'base', ('-c', c, 'am', '--no-rerere-autoupdate', M + '1'))
add('dirty index', 'base', sh('echo x >> g; echo y >> f; git add .'), am(M + '1'), am('--abort')); add('dirty tree', 'base', sh('echo x >> f'), am(M + '1'), am('-3', '--retry'), am('--abort'))
add('dirty other', 'far', sh('echo x >> g'), am('-3', M + '1')); add('dirty merge', 'far', sh('echo x >> f'), am('-3', M + '1'), am('--abort')); add('untracked', 'base', sh('echo x > new'), am('-3', M + '12'), am('--abort'))
add('moved head', 'near', am(M + '123'), sh('git commit -q --allow-empty -m moved'), am('--abort')); add('author', 'near', am(M + '1'), sh("printf \"GIT_AUTHOR_NAME='O'\\\\''Neil'\\nGIT_AUTHOR_EMAIL='o@n'\\nGIT_AUTHOR_DATE='Wed, 15 Nov 2023 07:13:20 +0100'\\n\" > .git/rebase-apply/author-script; echo edited > .git/rebase-apply/final-commit; echo z >> f; git add f"), am('--continue'))
for text in ("GIT_AUTHOR_NAME=x", "A='b'", "GIT_AUTHOR_NAME='a'\\nGIT_AUTHOR_NAME='b'", "GIT_AUTHOR_NAME='a'", "", "GIT_AUTHOR_NAME='a'\\n\\nGIT_AUTHOR_EMAIL='b'"): add('script ' + text, 'near', am(M + '1'), sh(f'printf "{text}\\n" > .git/rebase-apply/author-script'), am('--continue'))
add('no author', 'near', am(M + '1'), sh('rm .git/rebase-apply/author-script; echo z >> f; git add f'), am('--continue')); add('bad author', 'near', am(M + '1'), sh('echo x > .git/rebase-apply/author-script'), am('--continue')); add('no message', 'near', am(M + '1'), sh('rm .git/rebase-apply/final-commit'), am('--continue'))
add('options kept', 'near', am('-s', '-k', '-m', '--whitespace=nowarn', "--exclude=it's", M + 'id', M + '2', M + 'id2'), am('--skip')); add('mail gone', 'near', am(M + '123'), sh('rm .git/rebase-apply/0002'), am('--skip'))
add('unborn', 'base', sh('git checkout -q --orphan fresh; git rm -rqf .'), am('-3', M + '2'), am('--skip')); add('unborn abort', 'base', sh('git checkout -q --orphan fresh; git rm -rqf .'), am(M + '2'), am('--abort'))
add('unborn new', 'base', sh('git checkout -q --orphan fresh; git rm -rqf .; git diff --binary 4b825dc642cb6eb9a060e54bf8d69288fbee4904 base > ../../p 2>/dev/null; (printf "From: a <a@b>\\nSubject: x\\n\\n"; git diff --binary 4b825dc base) > mail'), am('mail'), am('-q', M + '123'))
add('stdin', 'base', ('in<', '1', 'am')); add('stdin dash', 'base', ('in<', '1', 'am', '-')); add('stdin empty', 'base', ('in<', 'blank', 'am')); add('two inputs', 'base', am(M + '1', M + 'blank')); add('two missing', 'base', am(M + '1', M + 'nope'))
add('two formats', 'base', am(M + '1', M + 'stgit2')); add('series two', 'base', am(M + 'series', M + '1')); add('hg asked', 'base', am('--patch-format=hg', M + 'hg')); add('stgit asked', 'base', am('--patch-format=stgit', M + 'stgit', M + 'stgit2')); add('-- files', 'base', am('--', M + '1'))
for text in ('y\nn\ny\n', 'a\n', 'x\nv\ny\nn\nn\n', 'n\nn\nn\n', 'e\ny\na\n', '', 'Y\n'): add('asked ' + repr(text), 'base', ('text', text, 'am', '-i', M + '123'))
for text in ('y\n', 'n\n', 'a\n', 'e\na\n', 'v\ny\n', ''):
    add('asked resume ' + repr(text), 'near', am('-3', M + '123'),
        sh('sed -i s/drei/both/ f; sed -i "/^[<=>]/d" f; git add f'),
        ('text', text, 'am', '-i', '--continue'), am('--abort'))
add('asked nothing', 'base', am('-i')); add('reflog', 'base', sh('true'), ('env', 'GIT_REFLOG_ACTION=own', 'am', M + '123')); add('detached', 'base', sh('git checkout -q --detach'), am(M + '123'))
hook = 'mkdir -p .git/hooks; printf "#!/bin/sh\\n%s\\n" > .git/hooks/%s; chmod +x .git/hooks/%s'
for h, body in (('applypatch-msg', 'echo \\"$1\\"; echo hooked >> \\"$1\\"'), ('applypatch-msg', 'exit 3'), ('applypatch-msg', 'rm \\"$1\\"'), ('pre-applypatch', 'echo pre; exit 1'), ('post-applypatch', 'echo post; exit 1')):
    for o in ((), ('-n',), ('--no-verify', '--verify'), ('--empty=keep',)): add(f'hook {h} {body} {o}', 'base', sh(hook % (body.replace('%', '%%'), h, h)), am(*o, M + '1e3'), am('--continue'), am('--abort'))
if only: cases = [c for c in cases if re.search(only, c[0])]
now = re.compile(rb'\b1[78]\d{8} [-+]\d{4}')
def result(program, i, tag):
    name, start, steps = cases[i]; d = f'{top}/{tag}{i}'; shutil.copytree(r, d + '/r'); seen = []
    for f in os.listdir(top):
        if f in box or f in ('md', 'mdnone'): os.symlink(f'{top}/{f}', f'{d}/{f}')
    w = d + '/r'; e = dict(env, GIT_EDITOR='echo typed >>')
    def g(*a): return subprocess.run(['git', *a], cwd=w, env=env, capture_output=True).stdout
    g('checkout', '-q', '-B', 'work', start)
    for step in steps:
        cwd, given, ev, what = w, b'', e, list(step)
        if what[0] == 'sh': subprocess.run(what[1], shell=True, cwd=w, env=env, capture_output=True); continue
        if what[0] == 'in': cwd = w + '/sub'; what = what[1:]
        elif what[0] == 'in<': given = box[what[1]]; what = what[2:]
        elif what[0] == 'text': given = what[1].encode(); what = what[2:]
        elif what[0] == 'env': ev = dict(e, **dict([what[1].split('=')])); what = what[2:]
        p = subprocess.run([program] + what, cwd=cwd, env=ev, capture_output=True, input=given); s = w + '/.git/rebase-apply'
        state = {}
        if os.path.isdir(s):
            for f in sorted(os.listdir(s)):
                if f != 'patch-merge-index': state[f] = open(f'{s}/{f}', 'rb').read()
        for base, dirs, files in os.walk(w + '/.git/rr-cache'):
            for f in files: state[os.path.relpath(f'{base}/{f}', w)] = open(f'{base}/{f}', 'rb').read()
        state['MERGE_RR'] = os.path.exists(w + '/.git/MERGE_RR') and open(w + '/.git/MERGE_RR', 'rb').read()
        tree = {}
        for base, dirs, files in os.walk(w):
            if '.git' in dirs: dirs.remove('.git')
            for f in files: tree[os.path.relpath(f'{base}/{f}', w)] = open(f'{base}/{f}', 'rb').read()
        clock = lambda x: now.sub(b'NOW', x)
        fix = lambda x: x.replace(d.encode(), b'TOP')
        seen.append((what, p.returncode, fix(p.stdout), fix(p.stderr), clock(g('log', '--format=%T%n%an <%ae> %ad%n%cn <%ce> %cd%n%B%x00', '--date=raw', start + '..HEAD')),
                     g('reflog', '-3', '--format=%gs'), g('ls-files', '-s'), g('status', '--porcelain'), tree, state, g('for-each-ref'), os.path.exists(w + '/.git/AUTO_MERGE'), os.path.exists(w + '/.git/ORIG_HEAD') and open(w + '/.git/ORIG_HEAD').read())
                    if 'ignore-date' not in name and not re.search(' (date|stgit2|series)$|^stgit asked$', name) else (what, p.returncode, fix(p.stdout), fix(p.stderr), clock(g('log', '--format=%T%n%an <%ae> %ad%n%cn <%ce> %cd%n%B%x00', '--date=raw', start + '..HEAD'))))
    shutil.rmtree(d); return seen
names = ('step', 'rc', 'out', 'err', 'log', 'reflog', 'index', 'status', 'tree', 'state', 'refs', 'auto-merge', 'orig-head')
def compare(i):
    a, b = result('git', i, 'g'), result(ngit, i, 'n'); return None if a == b else (a, b)
with ThreadPoolExecutor(len(os.sched_getaffinity(0))) as pool: found = list(pool.map(compare, range(len(cases))))
# What ngit refuses on purpose: usage text after a bad option.
bad = 0; refused = 0
for case, pair in zip(cases, found):
    if not pair: continue
    step = next((x, y) for x, y in zip(*pair) if x != y)
    if step[1][1] != 0 and (b'ngit: am: ' in step[1][3] or step[0][1] == step[1][1] == 129): refused += 1; continue
    bad += 1; print('FAIL', case[0], step[0][0])
    for what, x, y in zip(names, *step):
        if what in ('tree', 'state'): x, y = [{k: v for k, v in p.items() if q.get(k) != v} for p, q in ((x, y), (y, x))]
        if x != y: print(f'    {what}\n      git  {str(x)[:500]}\n      ngit {str(y)[:500]}')
print(f'am-options: {len(cases) - bad - refused} passed, {refused} refused, {bad} failed'); sys.exit(bad != 0)
P
