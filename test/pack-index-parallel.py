#!/usr/bin/env python3
"""Index received packs with worker processes and without; compare with git.

Usage: python3 test/pack-index-parallel.py
A pack of 2000 objects is resolved in parallel.  A pack whose deltas are bad
must give the message of the serial code, once, and leave no file behind.
"""
import hashlib
import os
import random
import struct
import subprocess
import sys
import tempfile
import zlib

HERE = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
DRIVER = '''
(progn
  (setq load-path (cons (getenv "PIP_LISP") load-path))
  (dolist (f '("ngit-windows" "ngit-native" "ngit-store" "ngit-pack" "ngit-transport-index"))
    (load (expand-file-name (concat f ".el") (getenv "PIP_LISP")) nil t))
  (when (getenv "PIP_SERIAL") (setq ngit-transport-index--parallel-threshold 100000000))
  (condition-case err
      (princ (car (ngit-transport-index-pack (getenv "PIP_PACK") (getenv "PIP_IDX"))))
    (error (princ (error-message-string err)))))
'''


def varint(n):
    out = bytearray()
    while n > 127:
        out.append(n & 127 | 128)
        n >>= 7
    return bytes(out + bytes([n]))


def header(kind, size):
    first, size, out = kind << 4 | size & 15, size >> 4, bytearray()
    while size:
        out.append(first | 128)
        first, size = size & 127, size >> 7
    return bytes(out + bytes([first]))


def distance(n):
    out = [n & 127]
    n >>= 7
    while n:
        n -= 1
        out.insert(0, n & 127 | 128)
        n >>= 7
    return bytes(out)


def oid(data):
    return hashlib.sha1(b'blob %d\0' % len(data) + data).digest()


def build(path, count, ref=lambda i: False, bad=None):
    """Write COUNT blobs: every eighth whole, the others deltas in chains."""
    rng = random.Random(7)
    body = b'PACK' + struct.pack('>II', 2, count)
    known = []
    for i in range(count):
        at = len(body)
        if i % 8 == 0:
            data = bytes(rng.randrange(256) for _ in range(rng.randrange(200, 900)))
            body += header(3, len(data)) + zlib.compress(data)
        else:
            base_at, base = known[-1 if i % 3 else -(i % 8)]
            tail = b'object %d\n' % i
            keep = len(base) - i % 5
            data = base[:keep] + tail
            size = len(data)
            if bad and bad[0] == i:
                if bad[1] == 'size':
                    size += 1
                elif bad[1] == 'copy':
                    keep += 60000
                elif bad[1] == 'base':
                    base += b'x'
            delta = (varint(len(base)) + varint(size) + bytes([0xb0]) +
                     struct.pack('<H', keep & 65535) + bytes([len(tail)]) + tail)
            if ref(i):
                body += header(7, len(delta)) + oid(known[-1 if i % 3 else -(i % 8)][1])
            else:
                body += header(6, len(delta)) + distance(at - base_at)
            body += zlib.compress(delta)
        known.append((at, data))
    with open(path, 'wb') as f:
        f.write(body + hashlib.sha1(body).digest())


def index(work, pack, serial):
    idx = os.path.join(work, 'out.idx')
    if os.path.exists(idx):
        os.unlink(idx)
    env = dict(os.environ, PIP_LISP=os.path.join(HERE, 'lisp'), PIP_PACK=pack, PIP_IDX=idx)
    if serial:
        env['PIP_SERIAL'] = '1'
    before = sorted(os.listdir(work))
    run = subprocess.run(['strace', '-f', '-e', 'trace=fork', '-o', os.path.join(work, 'trace'),
                          env.get('NGIT_NELISP', 'nelisp'), '--eval', DRIVER],
                         env=env, stdin=subprocess.DEVNULL, capture_output=True)
    data = None
    if os.path.exists(idx):
        with open(idx, 'rb') as f:
            data = f.read()
        os.unlink(idx)
    left = [n for n in os.listdir(work) if n not in before and n != 'trace']
    with open(os.path.join(work, 'trace')) as f:
        forks = f.read().count('fork(')
    return run.stdout, run.stderr, data, left, forks


def main():
    work = tempfile.mkdtemp(prefix='ngit-pack-index.')
    passed = failed = 0

    def check(name, good, *info):
        nonlocal passed, failed
        if good:
            passed += 1
        else:
            failed += 1
            print('FAIL', name, *info)

    cases = [
        ('ofs', 2000, {}, True), ('small', 1000, {}, False),
        ('ref', 2000, {'ref': lambda i: True}, False),
        ('late ref', 2000, {'ref': lambda i: i > 1500}, False),
        ('one ref', 2000, {'ref': lambda i: i == 1999}, False),
        ('bad size', 2000, {'bad': (1501, 'size')}, True),
        ('bad copy', 2000, {'bad': (1501, 'copy')}, True),
        ('bad base size', 2000, {'bad': (9, 'base')}, True)]
    for name, count, options, forks in cases:
        pack = os.path.join(work, name.replace(' ', '-') + '.pack')
        build(pack, count, **options)
        serial, parallel = index(work, pack, True), index(work, pack, False)
        check(name + ': serial and parallel', serial[:4] == parallel[:4],
              serial[:2], parallel[:2])
        check(name + ': workers', serial[4] == 0 and (parallel[4] > 0) == forks,
              serial[4], parallel[4])
        check(name + ': files left', not parallel[3], parallel[3])
        other = pack[:-5] + '.git.idx'
        git = subprocess.run(['git', 'index-pack', '--index-version=2', '-o', other, pack],
                             capture_output=True)
        if 'bad' in options:
            check(name + ': refused', git.returncode and parallel[2] is None and
                  parallel[0].startswith(b'fatal: ') or b'delta' in parallel[0], parallel[:2])
        else:
            with open(other, 'rb') as f:
                check(name + ': git index', f.read() == parallel[2], parallel[:2])
    print('pack-index-parallel: %d passed, %d failed (%s)' % (passed, failed, work))
    return 1 if failed else 0


if __name__ == '__main__':
    sys.exit(main())
