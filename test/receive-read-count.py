"""Count reads made by the actual receive-pack in a one-commit push."""

import os
from pathlib import Path
import subprocess as sp
import sys

git, root, scratch = sys.argv[1:]
root, scratch = Path(root), Path(scratch)
source = scratch / "long-source"
receiver = scratch / "long-receiver.git"
wrapper = scratch / "receive-counter"
counter = scratch / "reads"

env = dict(os.environ, GIT_CONFIG_NOSYSTEM="1", GIT_CONFIG_GLOBAL="/dev/null",
           GIT_AUTHOR_NAME="Test", GIT_AUTHOR_EMAIL="test@example.com",
           GIT_COMMITTER_NAME="Test", GIT_COMMITTER_EMAIL="test@example.com",
           NGIT_TEST_LISP=str(root / "lisp"), NGIT_TEST_READS=str(counter),
           NGIT_RECEIVE_MEASURE=str(root / "test/receive-read-count.el"),
           NGIT_RECEIVE_RUNTIME=os.environ.get("NGIT_NELISP", "nelisp"))

def run(*args, **kwargs):
    sp.run([git, *args], env=env, check=True, **kwargs)

run("init", "-q", "-b", "main", source)
commands = []
for i in range(2000):
    commands.append(f"commit refs/heads/main\ncommitter Test <test@example.com> {1700000000+i} +0000\ndata 1\nx\n")
    if i == 0:
        commands.append("M 100644 inline file\ndata 1\nx\nM 100644 inline stable\ndata 1\ny\n")
    commands.append("\n")
run("-C", source, "fast-import", "--quiet", input="".join(commands).encode())
run("clone", "-q", "--no-hardlinks", "--bare", source, receiver)
run("-C", source, "reset", "--hard", "-q", "HEAD")
(source / "file").write_text("new\n")
run("-C", source, "add", "file")
run("-C", source, "commit", "-qm", "one new commit")
wrapper.write_text('#!/bin/sh\nPATH="$NGIT_TEST_PATH" exec "$NGIT_RECEIVE_RUNTIME" --batch -Q -l "$NGIT_RECEIVE_MEASURE" -- "$@"\n')
wrapper.chmod(0o755)
run("-C", source, "push", "-q", f"--receive-pack={wrapper}", receiver, "main")
reads, packed_blobs = map(int, counter.read_text().split())
print(f"receive-pack read {reads} object bodies for one commit over 2,000", flush=True)
if reads > 16:
    raise RuntimeError("one-commit push exceeded the 16 object-read bound")
if not packed_blobs:
    raise RuntimeError("receive-pack did not check the reused packed blob's type")
run("-C", receiver, "fsck", "--strict")
