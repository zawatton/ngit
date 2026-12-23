"""Interrupt receive-pack at varied points and check its published refs."""

import os
from pathlib import Path
import random
import shutil
import subprocess
import sys
import time

ngit, git, scratch = sys.argv[1:]
scratch = Path(scratch)
source = scratch / "source"
template = scratch / "kill-template"
receiver = scratch / "kill-receiver"
env = dict(os.environ, PATH=str(scratch / "bin"), GIT_PROTOCOL="version=0")

def capture(*args, **kwargs):
    return subprocess.check_output([git, *args], **kwargs)

def pkt(payload):
    return f"{len(payload) + 4:04x}".encode() + payload

subprocess.run([git, "clone", "-q", "--bare", source, template], check=True)
old = capture("-C", source, "rev-parse", "HEAD").strip()
blob = capture("-C", source, "hash-object", "-w", "--stdin", input=os.urandom(131072)).strip()
tree = capture("-C", source, "mktree", input=b"100644 blob " + blob + b"\tfile\n").strip()
new = capture("-C", source, "commit-tree", tree, "-p", old, "-m", "kill test").strip()
pack = capture("-C", source, "pack-objects", "--stdout", "--revs",
               input=new + b"\n^" + old + b"\n")
capture("-C", template, "update-ref", "refs/heads/topic", old)
for name, delay in (("pre-receive", ".008"), ("update", ".012"), ("post-receive", ".18")):
    hook = template / "hooks" / name
    hook.write_text("#!/bin/sh\n/bin/sleep " + delay + "\n")
    hook.chmod(0o755)
command = (pkt(old + b" " + new + b" refs/heads/main\0report-status atomic\n")
           + pkt(old + b" " + new + b" refs/heads/topic\n") + b"0000" + pack)

trials = int(os.environ.get("NGIT_LOCAL_KILL_TRIALS", "200"))
rng = random.Random(0xE2473)
states = set()
for _ in range(trials):
    shutil.copytree(template, receiver)
    with subprocess.Popen([ngit, "receive-pack", receiver], env=env,
                          stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                          stderr=subprocess.DEVNULL) as process:
        while True:
            header = process.stdout.read(4)
            if len(header) != 4:
                raise RuntimeError("receive-pack exited during advertisement")
            size = int(header, 16)
            if not size:
                break
            if len(process.stdout.read(size - 4)) != size - 4:
                raise RuntimeError("short receive-pack advertisement")
        boundary = rng.randrange(len(command))
        process.stdin.write(command[:boundary])
        process.stdin.flush()
        if rng.randrange(4):
            process.stdin.write(command[boundary:])
            process.stdin.close()
        time.sleep(rng.uniform(0, .13))
        process.kill()
        if process.wait(timeout=5) != -9:
            raise RuntimeError("receive-pack finished before the test could interrupt it")
    values = tuple(capture("-C", receiver, "rev-parse", ref).strip()
                   for ref in ("refs/heads/main", "refs/heads/topic"))
    if any(value not in (old, new) for value in values):
        raise RuntimeError(f"ref published an invalid value: {values}")
    capture("-C", receiver, "fsck", "--strict", "--no-dangling")
    states.add(values)
    shutil.rmtree(receiver)

if trials >= 200 and not {(old, old), (new, new)} <= states:
    raise RuntimeError("kill trials did not cover both pre- and post-publication states")
print(f"{trials} SIGKILL trials passed git fsck --strict ({len(states)} ref states)")
