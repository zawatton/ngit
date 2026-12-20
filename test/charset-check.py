"""Write charset conversions and what iconv makes of them: NAME HEX RESULT lines.
Arguments: how many random texts per charset, the seed, and full for every code."""
import os, random, re, sys
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'tools'))
gen = __import__('gen-charsets')
count, rnd, full = int(sys.argv[1]), random.Random(int(sys.argv[2])), 'full' in sys.argv
top = os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'lisp', 'ngit-charset-names.el')
def case(shown, decode, data):
    text = decode(data)
    print(shown, data.hex() or '-', '!' if text is None else text.encode().hex() or '-')
def entries():
    for line in open(top):
        if line.startswith(' ('):
            part, *names = re.findall(r'[^ ()"\n]+', line)
            yield part, names
for part, names in list(entries()) + [('ascii', ['ANSI_X3.4-1968', 'US-ASCII', 'ASCII', 'US', 'CP367'])]:
    decode = gen.Charset(names[0])
    for name in names:
        gen.Charset(name)   # the C library knows every alias
        case(name.lower(), decode, b'a\\~\xb1\xb2 1\n')
    if part == 'stateful':
        bits = [b'\x1b(B', b'\x1b(J', b'\x1b$@', b'\x1b$B', b'\x1b(I', b'\x1b$A', b'\x1b$(C', b'\x1b$(D', b'\x1b.A', b'\x1b.F', b'\x1bN', b'\x1b$)C', b'\x1b', b'\x0e', b'\x0f', b'\n', b' ', b'\\', b'~']
        for _ in range(count * 4):
            case(names[0], decode, b''.join(rnd.choice(bits) if rnd.random() < .5 else bytes([rnd.randrange(0x21, 0x7f), rnd.randrange(0x21, 0x7f)]) if rnd.random() < .9 else bytes([rnd.randrange(256)]) for _ in range(rnd.randrange(1, 7))))
        if full:
            for shift in (b'\x1b$@', b'\x1b$B', b'\x1b$A', b'\x1b$(C', b'\x1b$(D', b'\x1b(J', b'\x1b$)C\x0e'):
                for a in range(128):
                    for b in range(128): case(names[0], decode, shift + bytes([a, b]))
        continue
    for a in range(256): case(names[0], decode, bytes([a]))
    if part not in ('single', 'ascii') and full:
        for a in range(128, 256):
            for b in range(256): case(names[0], decode, bytes([a, b]))
        if names[0].startswith('EUC-JP'):
            for a in range(128, 256):
                for b in range(128, 256): case(names[0], decode, bytes([0x8f, a, b]))
        if names[0] == 'GB18030':
            for i in range(0, 126 * 12600, 7): case(names[0], decode, bytes([0x81 + i // 12600, 0x30 + i // 1260 % 10, 0x81 + i // 10 % 126, 0x30 + i % 10]))
            for i in range(52020): case(names[0], decode, bytes([0x81 + i // 12600, 0x30 + i // 1260 % 10, 0x81 + i // 10 % 126, 0x30 + i % 10]))
    for _ in range(count):
        case(names[0], decode, bytes(rnd.choice((rnd.randrange(0xa1, 0xff), rnd.randrange(0x81, 0xff), rnd.randrange(0x30, 0x7f), rnd.randrange(256))) for _ in range(rnd.randrange(1, 9))))
