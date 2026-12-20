#!/usr/bin/env python3
"""Write lisp/ngit-charset-*.el, the tables behind lisp/ngit-charset.el.

Every byte sequence of each charset is decoded with the C library's iconv,
which is what git uses, so run this on a glibc system.  With --check the
files are compared instead of written.
"""
import ctypes, glob, os, sys

libc = ctypes.CDLL(None, use_errno=True)
libc.iconv_open.restype = ctypes.c_void_p
libc.iconv_open.argtypes = [ctypes.c_char_p] * 2
libc.iconv.restype = ctypes.c_size_t
libc.iconv.argtypes = [ctypes.c_void_p] * 5
FAIL = ctypes.c_size_t(-1).value


class Charset:
    def __init__(self, name):
        self.cd = libc.iconv_open(b'UTF-8', name.encode())
        if self.cd == ctypes.c_void_p(-1).value:
            raise LookupError(name)

    def __call__(self, data):
        """DATA as text, or None where git would refuse it."""
        libc.iconv(self.cd, None, None, None, None)
        size = len(data) * 8 + 16
        src, dst = ctypes.create_string_buffer(data, len(data) + 1), ctypes.create_string_buffer(size)
        ip, op = ctypes.c_void_p(ctypes.addressof(src)), ctypes.c_void_p(ctypes.addressof(dst))
        il, ol = ctypes.c_size_t(len(data)), ctypes.c_size_t(size)
        if libc.iconv(self.cd, ctypes.byref(ip), ctypes.byref(il), ctypes.byref(op), ctypes.byref(ol)) == FAIL:
            return None
        return dst.raw[:size - ol.value].decode()


# FILE: (NAME, the charset whose rows it shares)
MULTI = {
    'jp': [('EUC-JP', None), ('EUC-JP-MS', 'EUC-JP'), ('SJIS', None), ('CP932', 'SJIS')],
    'cn': [('EUC-CN', None), ('GBK', None), ('GB18030', 'GBK')],
    'kr': [('EUC-KR', None), ('UHC', None)],
    'tw': [('BIG5', None), ('BIG5HKSCS', 'BIG5')],
}
STATEFUL = ['ISO-2022-JP', 'ISO-2022-JP-2', 'ISO-2022-KR']


def module_names():
    """(module names, alias -> module) of the C library's configuration."""
    for top in ('/usr/lib/x86_64-linux-gnu/gconv', '/usr/lib64/gconv', '/usr/lib/gconv',
                '/usr/lib/aarch64-linux-gnu/gconv'):
        files = glob.glob(top + '/gconv-modules') + glob.glob(top + '/gconv-modules.d/*.conf')
        if files:
            break
    names, alias = set(), {}
    for file in files:
        for line in open(file, encoding='latin-1'):
            word = line.split()
            if line.startswith('alias'):
                alias[word[1].rstrip('/').upper()] = word[2].rstrip('/').upper()
            elif line.startswith('module'):
                names.update(x.rstrip('/').upper() for x in word[1:3] if x != 'INTERNAL')
    return names, alias


def lisp(text):
    out = ''
    for c in text:
        out += '\\' + c if c in '"\\' else '\\%03o' % ord(c) if ord(c) < 32 or ord(c) == 127 else c
    return '"' + out + '"'


def row(chars):
    """A string of CHARS; U+FFFD stands for an undefined code."""
    assert '\ufffd' not in chars
    return lisp(''.join(c or '\ufffd' for c in chars).rstrip('\ufffd'))


def low(decode):
    pairs = [(i, decode(bytes([i]))) for i in range(128)]
    assert all(c is None or len(c) == 1 for _, c in pairs)
    pairs = [(i, c) for i, c in pairs if c != chr(i)]
    return '(%s)' % ' '.join('(%d . %s)' % (i, ord(c) if c else 'nil') for i, c in pairs) if pairs else 'nil'


def high(decode):
    return [decode(bytes([i])) for i in range(128, 256)]


def single(names):
    out = []
    for name in sorted(names):
        try:
            decode = Charset(name)
        except LookupError:
            continue
        lows, highs = [decode(bytes([i])) for i in range(128)], high(decode)
        if sum(lows[i] == chr(i) for i in range(128)) < 120 or not any(highs) or '' in highs:
            continue
        every = lows + highs
        # A charset whose bytes do not stand alone is no single byte one.
        if all(decode(bytes([a, b])) == (None if every[a] is None or every[b] is None else every[a] + every[b])
               for a in range(256) for b in range(128, 256)) and all(
                   decode(bytes([a, b])) == (None if every[a] is None or every[b] is None else every[a] + every[b])
                   for a in range(128, 256) for b in range(128)):
            out.append((name, '[%s %s nil 0 nil nil nil]' % (low(decode), row(highs))))
    return out


def multi(name, parent, cache):
    decode = Charset(name)
    highs = high(decode)
    plain = [decode(bytes([i])) for i in range(128)] + highs
    rows, extra = {}, {}
    for a in range(128, 256):
        if highs[a - 128] is not None:
            continue
        chars = []
        for b in range(256):
            text = decode(bytes([a, b]))
            if text is not None and len(text) != 1:
                extra[a * 256 + b], text = text, None
            chars.append(text)
        if any(chars):
            rows[a] = chars
    least = min(b for chars in rows.values() for b in range(256) if chars[b])
    three = {}
    if name.startswith('EUC-JP'):
        for a in range(128, 256):
            chars = [decode(bytes([0x8f, a, b])) for b in range(256)]
            if any(chars):
                three[a] = chars
    ranges = []
    if name == 'GB18030':
        last = None
        for i in range(39420 + 12600):
            code = bytes([0x81 + i // 12600, 0x30 + i // 1260 % 10, 0x81 + i // 10 % 126, 0x30 + i % 10])
            text = decode(code)
            delta = None if text is None else ord(text) - i
            if delta != last:
                ranges.append((i, None if text is None else ord(text)))
                last = delta
        assert decode(b'\x90\x30\x81\x30') == '\U00010000' and decode(b'\xe3\x32\x9a\x35') == '\U0010ffff'
        assert decode(b'\xe3\x32\x9a\x36') is None and decode(b'\x8f\x30\x81\x30') is None
    assert not parent or cache[parent][0] == least, name
    base = cache[parent][1] if parent else {}
    base3 = cache[parent][2] if parent else {}
    cache[name] = (least, rows, three)
    none = [None] * 256

    def rowlist(new, old):
        return '(%s)' % '\n   '.join('(%d . %s)' % (a, row(new.get(a, none)[least:]))
                                     for a in range(128, 256) if new.get(a, none) != old.get(a, none))
    tail = ' '.join('(%d . %s)' % (k, lisp(v)) for k, v in extra.items())
    if ranges:
        tail = ' '.join('(%d . %s)' % (i, c if c else 'nil') for i, c in ranges)
    return (name, '[%s %s %s %d\n  %s\n  %s\n  (%s)]' % (
        low(decode), row(highs), lisp(parent) if parent else 'nil', least, rowlist(rows, base), rowlist(three, base3), tail))


def emit(part, what, tables):
    body = '\n'.join(' (%s . %s)' % (lisp(name), text) for name, text in tables)
    return f''';;; ngit-charset-{part}.el --- {what} -*- coding: utf-8; lexical-binding: t; -*-

;;; Commentary:

;; Written by tools/gen-charsets.py; do not edit.  See ngit-charset.el.

;;; Code:

(defconst ngit-charset-{part}-tables
 '(
{body}
 )
 "{what}, by name.")

(provide 'ngit-charset-{part})

;;; ngit-charset-{part}.el ends here
'''


def main():
    top = os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), 'lisp')
    names, alias = module_names()
    cache, files, part_of = {}, {}, {}
    singles = single(names)
    files['single'] = emit('single', 'Single byte charsets', singles)
    part_of.update((name, 'single') for name, _ in singles)
    for part, sets in MULTI.items():
        what = {'jp': 'Japanese', 'cn': 'Simplified Chinese', 'kr': 'Korean', 'tw': 'Traditional Chinese'}[part]
        files[part] = emit(part, what + ' charsets', [multi(name, parent, cache) for name, parent in sets])
        part_of.update((name, part) for name, _ in sets)
    part_of.update((name, 'stateful') for name in STATEFUL)
    lines = []
    for name in sorted(part_of):
        others = [a for a, target in sorted(alias.items()) if target == name]
        lines.append(' (%s %s)' % (part_of[name], ' '.join(lisp(x) for x in [name] + others)))
    files['names'] = f''';;; ngit-charset-names.el --- Charset names -*- lexical-binding: t; -*-

;;; Commentary:

;; Written by tools/gen-charsets.py; do not edit.  See ngit-charset.el.

;;; Code:

(defconst ngit-charset-names
 '(
{chr(10).join(lines)}
 )
 "Lists (PART NAME ALIAS...) of upper case charset names.")

(provide 'ngit-charset-names)

;;; ngit-charset-names.el ends here
'''
    status = 0
    for part, text in files.items():
        file = os.path.join(top, f'ngit-charset-{part}.el')
        if '--check' in sys.argv:
            if not os.path.exists(file) or open(file, encoding='utf-8').read() != text:
                print('differs:', file)
                status = 1
        else:
            open(file, 'w', encoding='utf-8').write(text)
    return status


if __name__ == '__main__':
    sys.exit(main())
