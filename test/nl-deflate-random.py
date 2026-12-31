#!/usr/bin/env python3
"""Compare the package nl-deflate with Python's zlib in both directions.

Usage: nl-deflate-random.py NELISP [--seed N] [--cases N]

Also checks that the machine code belongs to the kernel sources.
"""
import argparse, gzip, hashlib, os, random, re, subprocess, sys, tempfile, zlib

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
PROGRAM = r'''
(require 'nl-deflate)
(let ((coding-system-for-write 'no-conversion) (dir "@DIR@/"))
  (cl-flet ((bytes (name) (with-temp-buffer (set-buffer-multibyte nil)
                            (insert-file-contents-literally (concat dir name)) (buffer-string)))
            (save (name data) (with-temp-buffer (set-buffer-multibyte nil) (insert data)
                                (write-region (point-min) (point-max) (concat dir name) nil 'silent))))
    (dotimes (i @COUNT@)
      (let* ((data (bytes (format "%d.data" i))) (level (% i 10)))
        (dolist (f '(zlib gzip raw))
          (save (format "%d.%s.ours" i f) (nl-deflate-compress data f level))
          (princ (format "%d %s %s %d %d\n" i f
                         (condition-case e
                             (if (equal data (nl-deflate-decompress (bytes (format "%d.%s" i f)) f)) "same" "other")
                           (error (format "%S" e)))
                         (nl-deflate-crc32 data) (nl-deflate-adler32 data)))
          (princ (format "%d %s-damaged %s 0 0\n" i f
                         (condition-case nil
                             (if (equal data (nl-deflate-decompress (bytes (format "%d.%s.bad" i f)) f)) "same" "other")
                           (nl-deflate-error "error")))))))))
'''


def data(rng):
    size = rng.choice([0, 1, 2, 30, 257, 1000, 32768, 70000, 300000])
    kind = rng.randrange(4)
    if kind == 0:
        return rng.randbytes(size)
    if kind == 1:
        return bytes([rng.randrange(256)]) * size
    words = [rng.randbytes(rng.randrange(1, 12)) for _ in range(rng.choice([3, 40, 2000]))]
    out = b''.join(rng.choice(words) for _ in range(size // 5))
    return out[:size] if kind == 2 else out + rng.randbytes(50) + out[:size // 2]


def raw(content, level):
    c = zlib.compressobj(level, zlib.DEFLATED, -15)
    return c.compress(content) + c.flush()


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('nelisp')
    parser.add_argument('--seed', type=int, default=1)
    parser.add_argument('--cases', type=int, default=60)
    args = parser.parse_args()
    rng = random.Random(args.seed)
    bad = 0
    source = os.path.join(ROOT, 'packages/nl-deflate/src')
    hashes = re.findall(r'"([0-9a-f]{64})"', open(source + '/nl-deflate-code.el').read())
    for name, value in zip(('checksum', 'inflate', 'deflate'), hashes, strict=True):
        with open('%s/lisp/ngit-codec-%s-source.el' % (ROOT, name), 'rb') as f:
            if hashlib.sha256(f.read()).hexdigest() != value:
                bad += 1
                print('FAIL the code of %s is stale: run tools/make-nl-deflate-code.sh' % name)
    with tempfile.TemporaryDirectory(prefix='nl-deflate-') as folder:
        def save(name, content):
            with open(os.path.join(folder, name), 'wb') as f:
                f.write(content)
        contents = []
        for i in range(args.cases):
            content = data(rng)
            contents.append(content)
            save('%d.data' % i, content)
            level = rng.randrange(10)
            for form, packed in (('zlib', zlib.compress(content, level)), ('raw', raw(content, level)),
                                 ('gzip', gzip.compress(content, level))):
                save('%d.%s' % (i, form), packed)
                at = rng.randrange(len(packed))
                save('%d.%s.bad' % (i, form),
                     rng.choice([packed[:at], packed[:at] + bytes([packed[at] ^ (1 << rng.randrange(8))]) + packed[at + 1:]]))
        program = os.path.join(folder, 'run.el')
        with open(program, 'w') as f:
            f.write("(require 'cl-lib)" + PROGRAM.replace('@DIR@', folder).replace('@COUNT@', str(args.cases)))
        run = subprocess.run([args.nelisp, '-Q', '--batch', '-L', source, '-l', program],
                             capture_output=True, text=True, timeout=170, cwd=folder)
        rows = [line.split(' ') for line in run.stdout.splitlines()]
        if run.returncode or len(rows) != 6 * args.cases:
            sys.exit('exit %d, %d rows: %s' % (run.returncode, len(rows), (run.stderr + run.stdout)[-600:]))
        for row in rows:
            i, form = int(row[0]), row[1]
            content = contents[i]
            if form.endswith('-damaged'):
                # Raw data has no checksum, and gzip's header holds unused bytes.
                if row[2] == 'other' and not form.startswith('raw'):
                    bad += 1
                    print('FAIL case %d: damaged %s data accepted' % (i, form))
                continue
            with open(os.path.join(folder, '%d.%s.ours' % (i, form)), 'rb') as f:
                ours = f.read()
            try:
                back = {'zlib': zlib.decompress, 'gzip': gzip.decompress,
                        'raw': lambda b: zlib.decompress(b, -15)}[form](ours)
            except (zlib.error, OSError, EOFError) as error:
                back = error
            if back != content:
                bad += 1
                print('FAIL case %d %s: zlib cannot read ours' % (i, form))
            if row[2:] != ['same', str(zlib.crc32(content)), str(zlib.adler32(content))]:
                bad += 1
                print('FAIL case %d %s: %s' % (i, form, ' '.join(row[2:])[:200]))
    print('nl-deflate-random: %d cases, %d failures' % (args.cases, bad))
    return 1 if bad else 0


if __name__ == '__main__':
    sys.exit(main())
