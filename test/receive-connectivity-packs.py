"""Verify connectivity failures through receive-pack's wire interface."""

import os
from pathlib import Path
import subprocess as sp
import sys

git, root, scratch = sys.argv[1:]
root, scratch = Path(root), Path(scratch)
source = scratch / "pack-source.git"
missing = b"7" * 40
zero = b"0" * 40
env = dict(os.environ, GIT_CONFIG_NOSYSTEM="1", GIT_CONFIG_GLOBAL="/dev/null")
receiver_env = dict(env, PATH=os.environ["NGIT_TEST_PATH"], GIT_PROTOCOL="version=0")

def run(*command, **kwargs):
    return sp.check_output([git, *command], env=env, **kwargs)

def write(repo, kind, payload):
    return run("-C", repo, "hash-object", "-w", "-t", kind, "--stdin", input=payload).strip()

def commit(repo, tree, parent=None):
    ident = b" Test <test@example.com> 1700000000 +0000\n"
    return write(repo, "commit", b"tree " + tree + b"\n"
                 + (b"parent " + parent + b"\n" if parent else b"")
                 + b"author" + ident + b"committer" + ident + b"\ntest\n")

def tree(repo, blob):
    return write(repo, "tree", b"100644 file\0" + bytes.fromhex(blob.decode()))

def pkt(data):
    return f"{len(data) + 4:04x}".encode() + data

def push(repo, tip, objects, ok=False):
    pack = run("-C", source, "pack-objects", "--stdout", input=b"\n".join(objects) + b"\n")
    command = pkt(zero + b" " + tip + b" refs/heads/new\0report-status\n")
    process = sp.run([root / "bin/ngit", "receive-pack", repo],
                     input=command + b"0000" + pack, env=receiver_env, capture_output=True)
    if ok:
        assert b"ok refs/heads/new\n" in process.stdout, process
        assert run("-C", repo, "rev-parse", "refs/heads/new").strip() == tip
        run("-C", repo, "fsck", "--strict")
    else:
        assert b"ng refs/heads/new unpacker error\n" in process.stdout, process
        assert not run("-C", repo, "for-each-ref", "refs/heads/new")
        assert not list((repo / "objects" / "pack").glob("*.pack"))

run("init", "--bare", "-q", source)
blob = write(source, "blob", b"file\n")
good_tree = tree(source, blob)

for case in ("blob", "tree", "parent", "dangling"):
    repo = scratch / f"incomplete-{case}.git"
    run("init", "-q", "--bare", repo)
    if case == "blob":
        bad_tree = tree(source, missing)
        tip = commit(source, bad_tree)
        objects = [tip, bad_tree]
    elif case == "tree":
        tip = commit(source, missing)
        objects = [tip]
    else:
        parent = missing
        if case == "dangling":
            existing_blob = write(repo, "blob", b"file\n")
            parent = commit(repo, tree(repo, existing_blob), missing)
        tip = commit(source, good_tree, parent)
        objects = [tip, good_tree, blob]
    push(repo, tip, objects)

for case in ("shallow", "alternate"):
    repo = scratch / f"connectivity-{case}.git"
    run("init", "-q", "--bare", repo)
    store = repo
    if case == "alternate":
        store = scratch / "other.git"
        run("init", "-q", "--bare", store)
        (repo / "objects/info/alternates").write_text(str(store / "objects") + "\n")
    existing = write(store, "blob", b"file\n")
    parent = commit(store, tree(store, existing), missing if case == "shallow" else None)
    run("-C", store, "update-ref", "refs/heads/old", parent)
    if case == "shallow":
        (repo / "shallow").write_bytes(parent + b"\n")
    tip = commit(source, good_tree, parent)
    push(repo, tip, [tip], ok=True)

print("receive-pack rejected four incomplete packs and accepted shallow and alternate bases")
