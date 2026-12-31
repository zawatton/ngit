#!/usr/bin/env python3
"""Compare nl-ere with regcomp/regexec of the C library on random patterns.

Usage: ere-random.py NELISP [--seeds N,N] [--cases N] [--lisp DIR]

The patterns are rich in repetitions inside repetitions.  The extent of the
match must be equal.  Differing groups are only counted, because glibc's own
choice of groups under a repetition is not always the one POSIX describes.
"""
import argparse, ctypes, os, random, signal, subprocess, sys, tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
PROGRAM = r'''
(require 'nl-ere)
(let ((cases (with-temp-buffer (insert-file-contents "@CASES@")
                               (split-string (buffer-string) "\n" t)))
      (out nil))
  (dolist (line cases)
    (let* ((cut (string-search "\t" line))
           (pattern (substring line 0 cut)) (text (substring line (1+ cut)))
           (start (float-time))
           (result (condition-case nil
                       (if (nl-ere-search (nl-ere-compile pattern t) text)
                           (mapconcat (lambda (i) (format "%s,%s" (or (match-beginning i) -1)
                                                          (or (match-end i) -1)))
                                      '(0 1 2 3) " ")
                         "none")
                     (nl-ere-error "error"))))
      (push (format "%s\t%d\n" result (* 1000 (- (float-time) start))) out)))
  (princ (apply #'concat (nreverse out))))
'''


class Match(ctypes.Structure):
    _fields_ = [('so', ctypes.c_int), ('eo', ctypes.c_int)]


def pattern(rng, depth):
    if depth == 0 or rng.random() < 0.25:
        return rng.choice(['a', 'b', 'c', 'ab', '[ab]', '[^a]', '.', 'a'])
    kind = rng.randrange(5)
    if kind == 0:
        return pattern(rng, depth - 1) + pattern(rng, depth - 1)
    if kind == 1:
        return '(%s|%s)' % (pattern(rng, depth - 1), pattern(rng, depth - 1))
    return '(%s)%s' % (pattern(rng, depth - 1),
                       rng.choice(['*', '+', '?', '*', '+', '{2}', '{1,3}', '{0,6}']))


def expected(libc, expression, text):
    preg = ctypes.create_string_buffer(256)
    if libc.regcomp(preg, expression.encode(), 1):
        return 'error'
    found = (Match * 4)()
    rc = libc.regexec(preg, text.encode(), 4, found, 0)
    libc.regfree(preg)
    return 'none' if rc else ' '.join('%d,%d' % (m.so, m.eo) for m in found)


def limited(libc, expression, text):
    """What `expected' returns, or None when the C library needs over a second."""
    reader, writer = os.pipe()
    child = os.fork()
    if child == 0:
        signal.alarm(1)
        os.write(writer, expected(libc, expression, text).encode())
        os._exit(0)
    os.close(writer)
    with os.fdopen(reader, 'rb') as f:
        answer = f.read().decode()
    os.waitpid(child, 0)
    return answer or None


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('nelisp')
    parser.add_argument('--seeds', default='1,2')
    parser.add_argument('--cases', type=int, default=1000)
    parser.add_argument('--lisp', default=os.path.join(HERE, '../lisp'))
    parser.add_argument('--slow', type=int, default=1000, help='milliseconds per case')
    args = parser.parse_args()
    libc = ctypes.CDLL(None)
    total = bad = groups = slow = skipped = 0
    for seed in args.seeds.split(','):
        rng = random.Random(int(seed))
        cases = []
        for _ in range(args.cases):
            expression = pattern(rng, 4) + rng.choice(['', 'c', 'd', 'b'])
            letters = rng.choice(['a', 'ab', 'abc', 'aaab'])
            cases.append((expression, ''.join(rng.choice(letters)
                                              for _ in range(rng.choice([3, 8, 20, 30])))))
        with tempfile.TemporaryDirectory(prefix='ngit-ere-') as folder:
            table, program = os.path.join(folder, 'cases'), os.path.join(folder, 'run.el')
            with open(table, 'w') as f:
                f.writelines('%s\t%s\n' % case for case in cases)
            with open(program, 'w') as f:
                f.write(PROGRAM.replace('@CASES@', table))
            run = subprocess.run([args.nelisp, '-Q', '--batch', '-L', args.lisp, '-l', program],
                                 capture_output=True, text=True, timeout=170, cwd=folder,
                                 env=dict(os.environ, LC_ALL='C'))
        rows = [row.split('\t') for row in run.stdout.splitlines()]
        if len(rows) != len(cases):
            sys.exit('%d results for %d cases: %s' % (len(rows), len(cases), run.stderr[-500:]))
        for (expression, text), (got, took) in zip(cases, rows):
            want = limited(libc, expression, text)
            total += 1
            if int(took) > args.slow:
                slow += 1
                print('SLOW seed %s %s on %s: %s ms' % (seed, expression, text, took))
            if want is None:
                skipped += 1
            elif got.split(' ')[0] != want.split(' ')[0]:
                bad += 1
                print('FAIL seed %s %s on %s: C %s, nl-ere %s' % (seed, expression, text, want, got))
            elif got != want:
                groups += 1
    print('ere-random: %d cases, %d differences, %d slow, %d with other groups, '
          '%d too slow for the C library' % (total, bad, slow, groups, skipped))
    return 1 if bad or slow else 0


if __name__ == '__main__':
    sys.exit(main())
