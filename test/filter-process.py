"""Long-running filter for filter-convert.sh (gitattributes, "Long Running Filter Process").

It swaps the case of letters and logs every request.  The file name selects
other behavior: error, abort, crash, status2 (error after the content).
PROC_CAPS replaces the offered capabilities, PROC_VERSION the version.
"""
import os
import sys

inp, out = sys.stdin.buffer, sys.stdout.buffer
log = open(os.path.join(os.environ["F"], "..", "log"), "a")


def note(text):
    log.write(text + "\n")
    log.flush()


def read():
    head = inp.read(4)
    if len(head) < 4:
        return "eof"
    size = int(head, 16)
    return None if size == 0 else inp.read(size - 4)


def read_list():
    items = []
    while True:
        item = read()
        if item == "eof":
            return items if items else "eof"
        if item is None:
            return items
        items.append(item)


def write(*items):
    for item in items:
        if item is None:
            out.write(b"0000")
        else:
            out.write(b"%04x" % (len(item) + 4) + item)
    out.flush()


note("start")
note("hello %r" % read_list())
write(b"git-filter-server\n", b"version=%s\n" % os.environ.get("PROC_VERSION", "2").encode(), None)
if os.environ.get("PROC_VERSION"):
    # Wait to be killed: an early exit would race with the caller's signal.
    inp.read()
    sys.exit(0)
note("caps %r" % read_list())
caps = os.environ.get("PROC_CAPS", "clean smudge").split()
write(*[b"capability=%s\n" % c.encode() for c in caps], None)
while True:
    head = read_list()
    if head == "eof":
        note("stop")
        break
    note("request %r" % head)
    fields = dict(x.rstrip(b"\n").split(b"=", 1) for x in head)
    data = b"".join(read_list())
    note("size %d" % len(data))
    name = os.path.basename(fields.get(b"pathname", b"")).split(b".")[0]
    if name in (b"error", b"abort"):
        write(b"status=" + name + b"\n", None)
        continue
    if name == b"crash":
        sys.exit(1)
    write(b"status=success\n", None)
    data = data.swapcase()
    write(*[data[i:i + 65516] for i in range(0, len(data), 65516)], None)
    if name == b"status2":
        write(b"status=error\n", None)
    else:
        write(None)
