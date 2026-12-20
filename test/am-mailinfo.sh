#!/bin/sh
# Compare git am and ngit am on mails: multipart, base64, quoted-printable,
# flowed text, charsets, headers in the body, scissors, dates and mailboxes.
# NGIT_AM_RANDOM sets how many random mails are added.
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d "$TMPDIR/am-mail.XXXXXX") || exit 2
trap 'rm -rf "$out"' 0
python3 - "${NGIT:-$root/bin/ngit}" "$out" "${NGIT_AM_RANDOM:-200}" <<'P'
import base64, os, quopri, random, shutil, subprocess, sys
from concurrent.futures import ThreadPoolExecutor
ngit, top, extra = sys.argv[1], sys.argv[2], int(sys.argv[3])
env = dict(os.environ, GIT_CONFIG_GLOBAL='/dev/null', GIT_CONFIG_NOSYSTEM='1', LC_ALL='C', HOME=top, GIT_COMMITTER_DATE='1700009999 +0900',
           GIT_COMMITTER_NAME='Committer', GIT_COMMITTER_EMAIL='c@e', GIT_AUTHOR_DATE='1700000000 -0330')
r = top + '/r'; os.makedirs(r)
def git(*a, data=b'', **k):
    p = subprocess.run(['git', *a], cwd=r, env=dict(env, **k), capture_output=True, input=data); assert p.returncode == 0, (a, p.stderr); return p.stdout
def write(name, data): open(f'{r}/{name}', 'wb').write(data)
def commit(message, name='A U Thor', mail='a@t'): git('add', '-A'); git('commit', '-q', '-F', '-', data=message.encode(), GIT_AUTHOR_NAME=name, GIT_AUTHOR_EMAIL=mail)
git('init', '-q', '-b', 'main'); write('f', b'1\n2\n3\n'); commit('base\n'); git('tag', 'base')
write('f', b'1\ntwo \xc3\xbc = x\n3\n'); commit('second: a change\n\nFirst paragraph.\n\nSecond one\n\nSigned-off-by: O <o@o>\n', 'J\u00f6 Dots', 'j@d')
write('f', b'0\n1\ntwo \xc3\xbc = x\n3\n'); write('bin', bytes(range(256)) * 3); commit('third \u00fcnicode subject\n\n\u00fc body\n'); git('tag', 'tip')
patch = git('diff', 'base', 'tip~1')
cases = []   # (name, config, [mail, ...])
def add(name, *mails, config=()): cases.append((name, list(config), list(mails)))
def enc(how, data):
    return base64.encodebytes(data) if how == 'base64' else quopri.encodestring(data) if how == 'quoted-printable' else data
def mail(body, *headers, sender=b'From: A U <a@u>', subject=b'Subject: [PATCH] sub ject', date=b'Date: Wed, 15 Nov 2023 07:13:20 +0900'):
    return b'\n'.join([h for h in (sender, subject, date) if h] + list(headers)) + b'\n\n' + body
tail = b'---\n f | 2 +-\n\n' + patch + b'-- \n2.47.3\n\n'
F = b'From ' + b'a' * 40 + b' Mon Sep 17 00:00:00 2001\n'
for opt in ['', '--attach', '--inline', '--attach=B', '--from=Z <z@z>', '--from=Z <z@z> --attach', '--no-stat', '-p', '--signature=', '--no-signature', '--to=a@b --cc=c@d', '-s', '--no-encode-email-headers', '--thread', '--zero-commit', '--subject-prefix=ABC xyz', '-k', '--binary', '--notes', '--line-prefix=']:
    a = opt.split(' --') ; a = [a[0]] + ['--' + x for x in a[1:]] if opt else []
    add('fp ' + opt, git('format-patch', '--stdout', *a, 'base..tip'))
    add('fp files ' + opt, *[git('format-patch', '--stdout', *a, '-1', x) for x in ('tip~1', 'tip')])
add('mboxrd', git('-c', 'format.mboxrd=true', 'format-patch', '--stdout', 'base..tip'))
bodies = {'plain': b'Body line.\n\nMore.\n', 'empty': b'', 'blank': b'\n\n\nBody\n\n\n\nlast\n\n',
 'from': b'From: Real <real@x>\n\nBody\n', 'all': b'\nFrom: Real <real@x>\nSubject: real\n  subject\nDate: Thu, 16 Nov 2023 08:00:00 -0500\n\nBody\n', 'case': b'from: Low <l@x>\nBody\n',
 'noblank': b'Subject: other\nText right after\n\nFrom: No <n@n>\n', 'late': b'Text\nFrom: No <n@n>\n\n', 'twice': b'From: One <1@x>\nFrom: Two <2@x>\n\nB\n', 'patchtag': b'[PATCH] in body\nText\n', 'fromline': b'>' + F + b'From: Real <real@x>\n\nB\n', 'fromother': b'>From me\nB\n',
 'ctype': b'Content-Type: text/plain\nB\n', 'empty-from': b'From:\n\nB\n', 'encoded': b'Subject: =?utf-8?q?=C3=BC_x?=\n\nB\n', 'scissors': b'Intro\n\n-- >8 --\nSubject: after cut\n\nKept\n', 'scissors2': b'Hi\n- - 8< - cut here - 8< - -\nKept\n', 'notcut': b'a long line of words 8< here and more - - text\nB\n', 'dashes': b'--- text\n----\n- --\nB\n', 'index': b'Text\nIndex: foo\nnot message\n', 'cont': b'Subject: a\n\tb\n c\nText\n', 'trail': b'x  \t\ny\r\n z\n'}
for name, body in bodies.items():
    for config in ([], ['mailinfo.scissors=true']): add(f'body {name} {config}', mail(body + tail), config=config)
    add('attached ' + name, mail(b'preamble\n--XX\nContent-Type: text/plain; charset=utf-8\n\n' + body + b'---\n f | 2\n\n--XX\nContent-Type: text/x-patch; name="x"\nContent-Disposition: attachment\n\n' + patch + b'\n--XX--\nepilogue\n', b'MIME-Version: 1.0', b'Content-Type: multipart/mixed; boundary="XX"'))
for i, word in enumerate([b'=?utf-8?q?ok', b'=?utf-8', b'=?utf-8?x?abc?=', b'=?utf-8?q', b'=?no-such?q?abc?=', b'a =?utf-8?q?b?= =?bad', b'=?utf-8?b?AAA=?=', b'=?utf-8?q?a=00b?=']):
    add(f'word {i}', mail(b'B\n\nC\n' + tail, subject=b'Subject: ' + word)); add(f'word from {i}', mail(b'B\n' + tail, sender=b'From: ' + word + b' <a@u>'))
    add(f'word body {i}', mail(b'Subject: ' + word + b'\n\nB\n' + tail)); add(f'word type {i}', mail(b'B\n' + tail, b'Content-Type: text/plain; charset=' + word))
for i, name in enumerate([b"'Quoted'", b'.Dot.', b'\x01ctl\x02', b'a, b;', b'\\back\\', b',;:', b"'", b'a\x7f', b'\xc2\xa0nbsp\xc2\xa0']):
    add(f'crud {i}', mail(b'B\n' + tail, sender=b'From: ' + name + b' <a@u>')); add(f'crud mail {i}', mail(b'B\n' + tail, sender=b'From: N <' + name + b'@x' + name + b'>'))
add('boundaries', mail(b''.join(b'--%d\nContent-Type: multipart/mixed; boundary=%d\n\n' % (i, i + 1) for i in range(7)) + b'x\n' + tail, b'Content-Type: multipart/mixed; boundary=0'))
# Mails in the encodings of East Asia: text, subject, sender and in-body headers.
ja, zh, tw, ko = '日本語の本文です。', '简体中文正文', '繁體中文內容', '한국어 본문'
for cs, text in [('ISO-2022-JP', ja), ('iso-2022-jp', ja), ('ISO-2022-JP-2', ja), ('Shift_JIS', ja + 'ｶﾅ 表'), ('shift-jis', ja), ('SJIS', ja), ('CP932', ja + '①～'), ('Windows-31J', ja + '髙'),
                 ('EUC-JP', ja + 'ｶﾅ'), ('GB2312', zh), ('GBK', zh), ('GB18030', zh + '𠮷'), ('Big5', tw), ('EUC-KR', ko), ('ks_c_5601-1987', ko), ('ISO-2022-KR', ko), ('KOI8-R', 'Русский'), ('windows-1251', 'Русский'), ('ISO-8859-2', 'Žluťoučký')]:
    raw = text.encode({'cp932': 'cp932', 'windows-31j': 'cp932', 'ks_c_5601-1987': 'cp949'}.get(cs.lower(), cs)); c = cs.encode()
    word = lambda b: b'=?' + c + b'?B?' + base64.b64encode(b) + b'?='
    for how in ('8bit', 'base64', 'quoted-printable'):
        add(f'asia {cs} {how}', mail(enc(how, raw + b'\n\n' + raw + b' x\n' + tail), b'Content-Type: text/plain; charset=' + c, b'Content-Transfer-Encoding: ' + how.encode(), sender=b'From: ' + word(raw) + b' <a@u>', subject=b'Subject: [PATCH] ' + word(raw) + b'\n ' + word(raw)))
    add(f'asia q {cs}', mail(b'B\n' + tail, subject=b'Subject: =?' + c + b'?q?' + b''.join(b'=%02X' % x for x in raw) + b'?= end'))
    add(f'asia body {cs}', mail(b'From: ' + raw + b' <r@x>\nSubject: ' + raw + b'\n\n' + raw + b'\n' + tail, b'Content-Type: text/plain; charset="' + c + b'"'))
    add(f'asia parts {cs}', mail(b'--q\nContent-Type: text/plain; charset=' + c + b'\n\n' + raw + b'\n--q\nContent-Type: text/x-patch; charset=' + c + b'\n\n' + patch + b'--q--\n', b'Content-Type: multipart/mixed; boundary=q'))
    add(f'asia bad {cs}', mail(raw + b'\xff\xff\n' + tail, b'Content-Type: text/plain; charset=' + c))
    add(f'asia cut {cs}', mail(b'B\n' + tail, subject=b'Subject: ' + word(raw[:-1])))
for how in ('base64', 'quoted-printable', '8bit', 'BASE64', 'Quoted-Printable', 'x-unknown'):
    add('cte ' + how, mail(enc(how.lower(), b'Subject: in b\n\n=20 b\xc3\xb6dy \n\n' + tail), b'Content-Transfer-Encoding: ' + how.encode()))
    crlf = (b'b\xc3\xb6dy\n\n' + tail).replace(b'\n', b'\r\n')
    for config in ([], ['mailinfo.quotedCr=strip'], ['mailinfo.quotedCr=nowarn'], ['mailinfo.quotedCr=warn'], ['mailinfo.quotedCr=bad']): add(f'crlf {how} {config}', mail(enc(how.lower(), crlf), b'Content-Transfer-Encoding: ' + how.encode()), config=config)
    add('multi ' + how, mail(b'--a b\nContent-Transfer-Encoding: ' + how.encode() + b'\nSubject: part subject\nFrom: part\n\n' + enc(how.lower(), b'b\xc3\xb6dy without newline') + b'\n--a b\nContent-Type: text/x-patch\nContent-Transfer-Encoding: ' + how.encode() + b'\n\n' + enc(how.lower(), patch) + b'--a b--\n', b'Content-Type: multipart/mixed; boundary="a b"'))
add('qp odd', mail(b'a=3Db =zz =4 =\njoined=20\nend=\n\n' + enc('quoted-printable', tail), b'Content-Transfer-Encoding: quoted-printable'))
inner = b'--in\nContent-Type: text/plain\n\ninner text\n--in\nContent-Type: text/html\n\n<b>html</b>\n--in--\n'
add('nested', mail(b'--out\nContent-Type: multipart/alternative; boundary=in\n\n' + inner + b'\n--out\nContent-Type: text/x-patch\n\n' + patch + b'--out--\n', b'Content-Type: multipart/mixed;\n boundary=out'))
add('no end', mail(b'--q\n\nbody\n--q\n\n' + patch, b'content-type: Multipart/Mixed; BOUNDARY=q'))
add('no part', mail(b'nothing\n' + tail, b'Content-Type: multipart/mixed; boundary=q')); add('empty part', mail(b'--q\n--q\n\n' + patch + b'--q--\n', b'Content-Type: multipart/mixed; boundary=q'))
add('prefix boundary', mail(b'--q\n\nbody\n--quux\n\n' + patch + b'--q--\n', b'Content-Type: multipart/mixed; boundary=q'))
for cs, raw in {'iso-8859-1': b'b\xf6dy \xa4', 'ISO-8859-15': b'b\xf6dy \xa4 \xbd', 'latin1': b'\xe9', 'windows-1252': b'\x80 \x93q\x94 \xe9', 'utf-8': 'b\u00f6'.encode(), 'UTF8': 'b\u00f6'.encode(), 'us-ascii': b'plain', 'koi8-r': b'plain'}.items():
    add('charset ' + cs, mail(raw + b'\n' + tail, b'Content-Type: text/plain; charset=' + cs.encode()))
    add('charset quoted ' + cs, mail(raw + b'\n' + tail, b'Content-Type: text/plain; charset="' + cs.encode() + b'"; format=fixed'))
    add('header ' + cs, mail(tail, subject=b'Subject: =?' + cs.encode() + b'?q?' + b''.join(b'=%02X' % c for c in raw) + b'?= and =?' + cs.encode() + b'?B?' + base64.b64encode(raw) + b'?='))
flow = b'A flowed \nline that goes \non.\n\n stuffed\n >q\n-- \nsig\n' + tail.replace(b'\n ', b'\n  ')
for p in (b'format=flowed', b'format="Flowed"; delsp=yes', b'format=fixed'): add('flow ' + p.decode(), mail(flow, b'Content-Type: text/plain; ' + p))
for d in (b'Wed, 15 Nov 2023 07:13:20 +0900', b'15 Nov 2023 07:13:20 -0130', b'Wed,  5 Nov 2023 07:13:20 +0000 (GMT)', b'Wed, 5 Nov 2023 07:13:20 +0000', b'2023-11-15 07:13:20 +0200', b'@1700000000 +0100', b'1700000000 +0100', b'  Wed, 15 Nov 2023 \n 07:13:20 +0900  ', b'nonsense'): add('date ' + repr(d), mail(tail, date=b'Date: ' + d))
for s in (b'Subject: [PATCH 1/2] Re: [x] y [z]', b'Subject: Re: re: fw: a', b'Subject: : a', b'Subject: [unclosed', b'Subject:', b'Subject: [PATCH]', b'Subject:tight', b'SUBJECT: upper', b'Subject: a\n\tb\n  c', b'Subject: one\nSubject: two', None): add('subject ' + repr(s), mail(b'B\n' + tail, subject=s))
for s in (b'From: a@b', b'From: "Q, R" <q@r>', b'From: n (c) <n@m>', b'From: m@n (Name Here)', b'From: =?UTF-8?q?J=C3=B6?= <j@x>', b'From: NoAt <noat>', b'From: ' + b'x' * 70 + b' <l@l>', b'From: A <a@b>, B <c@d>', b'From: B\n <b@c>', b'From: only', None): add('sender ' + repr(s), mail(b'B\n' + tail, sender=s))
one = mail(b'B\n' + tail); two = git('format-patch', '--stdout', '-1', 'tip')
add('two files', F + one, two); add('bare then mbox', one, two); add('mbox join', F + one + two); add('real mbox', b'From x@y Wed Nov 15 07:13:20 2023\n' + one + b'\n' + two); add('from text', mail(b'x\nFrom here 12:34 we go on and on and on\nB\n' + tail)); add('bare from inside', one.replace(b'\nB\n', b'\nB\n' + F + b'C\n'))
add('from inside', F + one.replace(b'\nB\n', b'\nB\nFrom here: not a separator line at all\nC\n')); add('leading blank', b'\n\n' + F + one); add('subject first', b'Subject: z\n' + one); add('received first', b'Received: x\n by y\n' + one); add('crlf file', (F + one).replace(b'\n', b'\r\n')); add('not mail', b'hello world\nthis is no mail\n'); add('no patch', mail(b'From: X <x@x>\n\njust text\n')); add('no body', mail(b'')); add('bad patch', mail(b'B\n' + tail.replace(b'-2', b'-9')))
add('no blank', b'From: a@b\nSubject: x\nDate: Wed, 15 Nov 2023 07:13:20 +0900\n' + patch); add('no final newline', mail(b'B\n---\n' + patch[:-1]))
rnd = random.Random(int(os.environ.get('NGIT_AM_SEED', '5')))
for i in range(extra):
    body = b''.join(rnd.choice([b'text\n', b'\n', b'From: R <r@r>\n', b'Subject: s\n', b' cont\n', b'Date: Wed, 15 Nov 2023 01:02:03 +0000\n', b'---\n', b'--- x\n', b'-- >8 --\n', b'[PATCH] q\n', b'>From z\n', b'k: v\n', b'--YY\n', b'b\xc3\xb6\n', b'long \n', b'=3D=\n', b'-- \n']) for _ in range(rnd.randint(0, 7)))
    how = rnd.choice(['8bit', 'base64', 'quoted-printable']); extra_h = rnd.choice([[], [b'Content-Type: text/plain; charset=utf-8; format=flowed'], [b'Content-Type: text/plain; charset=iso-8859-1']]); config = rnd.choice([[], ['mailinfo.scissors=true']])
    if rnd.random() < .5: add(f'random {i}', mail(enc(how, body + tail), b'Content-Transfer-Encoding: ' + how.encode(), *extra_h), config=config)
    else: add(f'random multi {i}', mail(b'pre\n--YY\n' + b'\n'.join(extra_h + [b'Content-Transfer-Encoding: ' + how.encode()]) + b'\n\n' + enc(how, body) + b'--YY\nContent-Type: text/x-patch\n\n' + patch + rnd.choice([b'--YY--\n', b'', b'\n--YY\n\nthird\n--YY--\n']), b'Content-Type: multipart/mixed; boundary=YY'), config=config)
def result(program, i, tag):
    name, config, mails = cases[i]; d = f'{top}/{tag}{i}'; shutil.copytree(r, d + '/r')
    def g(*a): return subprocess.run(['git', *a], cwd=d + '/r', env=env, capture_output=True)
    g('reset', '-q', '--hard', 'base'); files = []
    for n, m in enumerate(mails): open(f'{d}/{n}', 'wb').write(m); files.append(f'../{n}')
    p = subprocess.run([program] + [x for c in config for x in ('-c', c)] + ['am'] + files, cwd=d + '/r', env=env, capture_output=True, stdin=subprocess.DEVNULL)
    state = {}; s = d + '/r/.git/rebase-apply'
    for f in ('info', 'msg', 'patch', 'author-script', 'final-commit', 'next', 'last'):
        if os.path.exists(f'{s}/{f}'): state[f] = open(f'{s}/{f}', 'rb').read()
    log = g('log', '--format=%T%n%an <%ae> %ad%n%B%x00', '--date=raw', 'base..HEAD').stdout; st = g('status', '--porcelain').stdout
    shutil.rmtree(d); return p.returncode, p.stdout, p.stderr, log, st, state
def compare(i):
    a, b = result('git', i, 'g'), result(ngit, i, 'n'); return None if a == b else (a, b)
with ThreadPoolExecutor(len(os.sched_getaffinity(0))) as pool: found = list(pool.map(compare, range(len(cases))))
bad = 0; applied = 0
for case, pair in zip(cases, found):
    if pair:
        bad += 1; print('FAIL', case[0], case[1])
        for what, x, y in zip(('rc', 'out', 'err', 'log', 'status', 'state'), *pair):
            if what == 'state': x, y = [{k: v for k, v in p.items() if q.get(k) != v} for p, q in ((x, y), (y, x))]
            if x != y: print(f'    {what}\n      git  {str(x)[:400]}\n      ngit {str(y)[:400]}')
print(f'am-mailinfo: {len(cases) - bad} passed, {bad} failed'); sys.exit(bad != 0)
P
