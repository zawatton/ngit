#!/usr/bin/env python3
"""Compare the package nl-xdiff with git's diff on random pairs of files.

Usage: nl-xdiff-random.py NELISP [--seeds N] [--cases N]

The machine code path and the Lisp path are both compared.  Also checks
that the machine code belongs to the kernel source.
"""
import argparse, hashlib, os, random, re, subprocess, sys, tempfile

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
# name, git arguments, context, Lisp options
VARIANTS = [('u3', [], 3, 'nil'), ('u0', [], 0, 'nil'), ('u8', [], 8, 'nil'),
            ('min', ['--minimal'], 3, "'(:minimal t)"),
            ('min0', ['--minimal'], 0, "'(:minimal t)"),
            ('noind', ['--no-indent-heuristic'], 3, "'(:no-indent-heuristic t)"),
            ('noind0', ['--no-indent-heuristic'], 0, "'(:no-indent-heuristic t)")]
NUMSTAT = [('num', [], 'nil'), ('nummin', ['--minimal'], "'(:minimal t)")]
PROGRAM = r'''
(require 'nl-xdiff)
(let ((coding-system-for-write 'no-conversion) (dir "@DIR@/"))
  (cl-flet ((bytes (name) (with-temp-buffer (set-buffer-multibyte nil)
                            (insert-file-contents-literally (concat dir name)) (buffer-string)))
            (save (name data) (with-temp-buffer (set-buffer-multibyte nil) (insert data)
                                (write-region (point-min) (point-max) (concat dir name) nil 'silent))))
    (unless (nl-xdiff-native-p) (error "The machine code is not used"))
    (dotimes (i @COUNT@)
      (let ((a (bytes (format "%d.a" i))) (b (bytes (format "%d.b" i))))
        (dolist (path '(("n" . nil) ("l" . t)))
          (let ((nl-xdiff-disable-native (cdr path)))
@FORMS@
            ))))))
'''

WORDS = [b'', b'{', b'}', b'  x = 1;', b'\ty++;', b'int f()', b'g() {', b'    return;', b'_a: ',
         b'$v', b' * note', b'\xc3\xa9t\xc3\xa9()', b'f\xff\xfe()', b'nul\0byte', b'cr\r']


def line(rng, vocabulary):
    return rng.choice(vocabulary)


def vocabulary(rng):
    kind = rng.randrange(6)
    if kind == 0:  # many equal lines
        return [b'a', b'b', b''], b'\n'
    if kind == 1:  # CR LF
        return WORDS, b'\r\n'
    if kind == 2:  # long lines, also long function names
        return [b'func_' + bytes([97 + i]) * rng.randrange(60, 400) for i in range(5)] + [
            b'x' * 70 + b'\xe3\x81\x82' * 20, b'  ' + b'y' * 5000], b'\n'
    if kind == 3:  # arbitrary bytes
        return [bytes(rng.choice(range(256)) for _ in range(rng.randrange(0, 12))).replace(b'\n', b'')
                for _ in range(30)], b'\n'
    if kind == 4:  # indented blocks
        return [b' ' * rng.randrange(0, 9) + rng.choice(WORDS[:8]) for _ in range(20)] + [b''] * 5, b'\n'
    return WORDS + [b'line %d' % i for i in range(200)], b'\n'


def edit(rng, lines, words):
    out = list(lines)
    for _ in range(rng.choice([0, 1, 1, 2, 5, 20, len(lines) // 10])):
        at = rng.randrange(len(out) + 1)
        span = rng.choice([1, 1, 2, 7, 40])
        kind = rng.randrange(4)
        block = [line(rng, words) for _ in range(span)]
        if kind == 0:
            out[at:at] = block
        elif kind == 1:
            del out[at:at + span]
        elif kind == 2:
            out[at:at + span] = block
        else:
            out[at:at] = out[max(0, at - span):at]
    return out


def pair(rng, large):
    words, end = vocabulary(rng)
    size = rng.randrange(3000, 5000) if large else rng.choice([0, 1, 2, 3, 6, 12, 40, 150, 700])
    old = [line(rng, words) for _ in range(size)]
    if rng.randrange(8) == 0:
        new = [line(rng, words) for _ in range(rng.randrange(size + 1))]
    else:
        new = edit(rng, old, words)
    files = []
    for lines in (old, new):
        data = b''.join(x + end for x in lines)
        if data and rng.randrange(4) == 0:
            data = data[:-len(end)]
        files.append(data)
    if rng.randrange(20) == 0:
        files[rng.randrange(2)] = b''
    return files


def git(folder, i, arguments):
    env = dict(os.environ, LC_ALL='C', GIT_CONFIG_GLOBAL='/dev/null', GIT_CONFIG_NOSYSTEM='1')
    env.pop('GIT_DIFF_OPTS', None)
    # The attribute, unlike -a, also makes --numstat count files with NUL.
    result = subprocess.run(['git', '-c', 'core.attributesFile=attributes', 'diff', '--no-index',
                             '--no-color', '--no-ext-diff']
                            + arguments + ['%d.a' % i, '%d.b' % i],
                            cwd=folder, env=env, capture_output=True)
    if result.returncode not in (0, 1):
        sys.exit('git failed: %s' % result.stderr.decode(errors='replace'))
    return result.stdout


def hunks(output):
    at = output.find(b'\n@@')
    return output[at + 1:] if at >= 0 else b''


def changes(text):
    """The (old start, old count, new start, new count) of the hunks TEXT."""
    found, run = [], None
    old = new = 0
    for row in text.split(b'\n'):
        header = re.match(rb'@@ -(\d+)(?:,(\d+))? \+(\d+)(?:,(\d+))? @@', row)
        if header:
            run = None
            start, count, other, size = header.groups()
            old = int(start) - (0 if count == b'0' else 1)
            new = int(other) - (0 if size == b'0' else 1)
        elif row[:1] in (b'-', b'+'):
            if run is None:
                run = [old, 0, new, 0]
                found.append(run)
            if row[:1] == b'-':
                run[1] += 1
                old += 1
            else:
                run[3] += 1
                new += 1
        elif row[:1] == b' ':
            run = None
            old += 1
            new += 1
    return ''.join('(%d %d %d %d)' % tuple(r) for r in found).encode()


def stale_code():
    source = os.path.join(ROOT, 'lisp/ngit-codec-xdiff-source.el')
    with open(source, 'rb') as f:
        digest = hashlib.sha256(f.read()).hexdigest()
    with open(os.path.join(ROOT, 'packages/nl-xdiff/src/nl-xdiff-code.el'), 'rb') as f:
        return re.findall(rb'"([0-9a-f]{64})"', f.read()) != [digest.encode()]


def run_seed(nelisp, seed, cases):
    rng = random.Random(seed)
    bad = 0
    with tempfile.TemporaryDirectory(prefix='nl-xdiff-') as folder:
        def path(name):
            return os.path.join(folder, name)
        with open(path('attributes'), 'w') as f:
            f.write('* diff\n')
        for i in range(cases):
            for suffix, data in zip('ab', pair(rng, large=i == 0)):
                with open(path('%d.%s' % (i, suffix)), 'wb') as f:
                    f.write(data)
        forms = []
        for name, _, context, options in VARIANTS:
            forms.append('(save (format "%%d.%%s.%s" i (car path)) (nl-xdiff-unified a b %d %s))'
                         % (name, context, options))
        for name, _, options in NUMSTAT:
            forms.append('(save (format "%%d.%%s.%s" i (car path)) (let ((s (nl-xdiff-stat a b %s)))'
                         ' (format "%%d\\t%%d" (car s) (cdr s))))' % (name, options))
        forms.append('(save (format "%d.%s.changes" i (car path))'
                     ' (mapconcat (lambda (c) (format "%S" c)) (nl-xdiff-changes a b) ""))')
        with open(path('run.el'), 'w') as f:
            f.write(PROGRAM.replace('@DIR@', folder).replace('@COUNT@', str(cases))
                    .replace('@FORMS@', '\n'.join(forms)))
        result = subprocess.run([nelisp, '-Q', '--batch', '-L', os.path.join(ROOT, 'packages/nl-xdiff/src'),
                                 '-l', path('run.el')], capture_output=True, timeout=900)
        if result.returncode:
            print('FAIL seed %d: %s' % (seed, (result.stdout + result.stderr)[-600:]))
            return 1
        for i in range(cases):
            expected = {name: hunks(git(folder, i, arguments + ['-U%d' % context]))
                        for name, arguments, context, _ in VARIANTS}
            for name, arguments, _ in NUMSTAT:
                row = git(folder, i, arguments + ['--numstat']).split(b'\t')
                expected[name] = b'\t'.join(row[:2]) if len(row) > 2 else b'0\t0'
            expected['changes'] = changes(expected['u3'])
            for name, want in expected.items():
                for which in 'nl':
                    with open(path('%d.%s.%s' % (i, which, name)), 'rb') as f:
                        got = f.read()
                    if got != want:
                        bad += 1
                        if bad <= 5:
                            print('FAIL seed %d case %d %s %s' % (seed, i, name,
                                                                  'native' if which == 'n' else 'Lisp'))
    return bad


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('nelisp')
    parser.add_argument('--seeds', type=int, default=8)
    parser.add_argument('--cases', type=int, default=40)
    args = parser.parse_args()
    bad = 0
    if stale_code():
        bad += 1
        print('FAIL the code of xdiff is stale: run tools/make-nl-xdiff-code.sh')
    for seed in range(1, args.seeds + 1):
        bad += run_seed(args.nelisp, seed, args.cases)
    print('nl-xdiff-random: %d cases, %d comparisons each, %d failures'
          % (args.seeds * args.cases, 2 * (len(VARIANTS) + len(NUMSTAT) + 1), bad))
    sys.exit(1 if bad else 0)


if __name__ == '__main__':
    main()
