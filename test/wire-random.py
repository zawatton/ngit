#!/usr/bin/env python3
"""Compare Git wire commands and remote helpers with Git locally.

Usage: wire-random.py NGIT --seeds S[,S2|A-B] --seconds N [--workers N] [--keep]
"""
import argparse
from concurrent.futures import ProcessPoolExecutor, as_completed
import os
from pathlib import Path
import random
import re
import select
import shutil
import socket
import subprocess
import sys
import tempfile
import time

ENV = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           LC_ALL="C", GIT_PAGER="cat", PAGER="cat",
           GIT_AUTHOR_NAME="Wire Test", GIT_AUTHOR_EMAIL="wire@example.invalid",
           GIT_COMMITTER_NAME="Wire Test", GIT_COMMITTER_EMAIL="wire@example.invalid")
OPTIONS = [[], ["--heads"], ["--tags"], ["--refs"], ["--symref"],
           ["--heads", "--symref"], ["--tags", "--refs"], ["-q"], ["--exit-code"]]


def seeds(value):
    result = []
    for part in value.split(","):
        if "-" in part:
            first, last = map(int, part.split("-", 1))
            result.extend(range(first, last + 1))
        else:
            result.append(int(part))
    return result


def run(argv, env=ENV, timeout=20, cwd=None, stdin_data=None):
    return subprocess.run(argv, env=env,
                          input=stdin_data,
                          stdin=subprocess.DEVNULL if stdin_data is None else None,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                          timeout=timeout, cwd=cwd)


def git_stderr(result):
    return result.stderr


def setup_case(git, home, rng, keep):
    # The shell owns repository creation and enters a fresh mktemp directory.
    branch = rng.choice(["main", "topic", "feature/x", "café"])
    tag = rng.choice(["v1", "release/one", "été"])
    script = r'''cd "$(mktemp -d)" || exit 1
repo="$PWD/repo.git"
work="$PWD/work"
gitcmd() { "$WIRE_GIT" "$@"; }
gitcmd init --bare --quiet "$repo" || exit 1
gitcmd --git-dir="$repo" config receive.advertisePushOptions true || exit 1
gitcmd init --quiet -b main "$PWD/ref-fetch" || exit 1
gitcmd init --quiet -b main "$PWD/ngit-fetch" || exit 1
gitcmd init --quiet -b "$WIRE_BRANCH" "$work" || exit 1
gitcmd -C "$work" config user.name "Wire Test" || exit 1
gitcmd -C "$work" config user.email wire@example.invalid || exit 1
printf '%s\n' "$WIRE_SEED" > "$work/file"
gitcmd -C "$work" add file || exit 1
gitcmd -C "$work" commit --quiet -m initial || exit 1
gitcmd -C "$work" tag "$WIRE_TAG" || exit 1
gitcmd -C "$work" push --quiet "$repo" "HEAD:refs/heads/$WIRE_BRANCH" || exit 1
gitcmd -C "$work" push --quiet --tags "$repo" || exit 1
gitcmd --git-dir="$repo" symbolic-ref HEAD "refs/heads/$WIRE_BRANCH" || exit 1
touch "$repo/git-daemon-export-ok"
cp -a "$repo" "$PWD/ref-remote.git" || exit 1
cp -a "$repo" "$PWD/ngit-remote.git" || exit 1
printf '%s\n' second >> "$work/file"
gitcmd -C "$work" add file || exit 1
gitcmd -C "$work" commit --quiet -m second || exit 1
printf '%s\n' "$PWD"
'''
    env = dict(ENV, HOME=home, WIRE_GIT=git, WIRE_BRANCH=branch,
               WIRE_TAG=tag, WIRE_SEED=str(rng.randrange(1000000)))
    result = subprocess.run(["bash", "-c", script], env=env, stdin=subprocess.DEVNULL,
                            stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=60)
    if result.returncode:
        raise RuntimeError("repository setup failed: " + result.stderr.decode("utf-8", "replace"))
    root = result.stdout.decode().strip()
    return root, (lambda: shutil.rmtree(root, ignore_errors=True)), branch, tag


def snapshot(root):
    result = {}
    for base, dirs, files in os.walk(os.path.join(root, "repo.git")):
        dirs.sort(); files.sort()
        for name in files:
            path = os.path.join(base, name)
            rel = os.path.relpath(path, root)
            with open(path, "rb") as stream:
                result[rel] = stream.read()
    return result


def directory_snapshot(root, parallel_fetch=False):
    result = {}
    for base, dirs, files in os.walk(root):
        dirs.sort(); files.sort()
        for name in dirs + files:
            path = os.path.join(base, name)
            rel = os.path.relpath(path, root)
            if (rel in (".git/index", "index") or rel.startswith((".git/objects/", "objects/"))):
                continue
            if os.path.islink(path):
                result[rel] = ("link", os.readlink(path))
            elif os.path.isfile(path):
                with open(path, "rb") as stream:
                    data = stream.read()
                if rel.startswith((".git/logs/", "logs/")):
                    data = re.sub(rb" ([0-9]+) ([+-][0-9]{4})\t", rb" TIME TZ\t", data)
                    data = data.replace(b"ref-remote.git", b"ngit-remote.git")
                if parallel_fetch and rel == ".git/FETCH_HEAD":
                    data = b"".join(sorted(data.splitlines(keepends=True)))
                result[rel] = ("file", data)
            else:
                result[rel] = ("dir", "")
    return result


def object_inventory(ngit, git, repo, home):
    args = ["cat-file", "--batch-all-objects",
            "--batch-check=%(objectname) %(objecttype) %(objectsize)"]
    ref = run([git, "-C", repo, *args], dict(ENV, HOME=home))
    native = run([ngit, "-C", repo, *args], dict(ENV, HOME=home,
                 NGIT_NO_IMAGE="1", NGIT_NO_ELC="1", NGIT_CLIENT="0"))
    return ref.returncode == native.returncode and ref.stdout == native.stdout


def listener_ready(port, process):
    deadline = time.monotonic() + 10
    while time.monotonic() < deadline:
        if process.poll() is not None:
            return False
        probe = socket.socket()
        try:
            probe.bind(("127.0.0.1", port))
        except OSError:
            probe.close()
            return True
        probe.close()
        time.sleep(0.02)
    return False


def remote_helper_case(seed, ngit, git, home):
    env = dict(ENV, HOME=home)
    if seed % 2:
        command = "remote-ext"
        with tempfile.TemporaryDirectory(prefix="wire-ext-") as directory:
            script = os.path.join(directory, "echo-args.py")
            with open(script, "w", encoding="utf-8") as fixture:
                fixture.write(
                    "import os, sys\n"
                    "print(repr(sys.argv[1:]), file=sys.stderr)\n"
                    "for key in ('GIT_EXT_SERVICE', 'GIT_EXT_SERVICE_NOPREFIX'):\n"
                    "    print(os.environ.get(key), file=sys.stderr)\n"
                    "if sys.argv[-1] == 'request':\n"
                    "    size = int(sys.stdin.buffer.read(4), 16)\n"
                    "    print(repr(sys.stdin.buffer.read(size - 4)), file=sys.stderr)\n"
                )
            words = [sys.executable, script]
            template = " ".join(word.replace("%", "%%").replace(" ", "% ") for word in words)
            template += " %s %S ref% name %%literal"
            if seed % 3 == 0:
                template += " request %G/repository %Vlocalhost"
            args = [command, "fixture", template]
            request = b"capabilities\nconnect git-upload-pack\n"
            results = [run([exe, *args], env, cwd=directory, stdin_data=request)
                       for exe in (git, ngit)]
            states = [(r.returncode, r.stdout, r.stderr) for r in results]
    else:
        command = "remote-fd"
        states = []
        payload = b"data\0to\xffthe peer"
        reply = b"reply\0from\x80the peer"

        def read_output(peer, length):
            actual = bytearray()
            while len(actual) < length:
                if not select.select([peer.stdout], [], [], 5)[0]:
                    raise TimeoutError("remote-fd did not produce its expected output")
                block = os.read(peer.stdout.fileno(), length - len(actual))
                if not block:
                    raise RuntimeError("remote-fd ended output during transfer")
                actual.extend(block)
            return bytes(actual)

        for exe in (git, ngit):
            client, server = socket.socketpair()
            with client, server:
                server.settimeout(5)
                fd = client.fileno()
                with subprocess.Popen(
                        [exe, command, "fixture", f"{fd}/description"],
                        stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                        pass_fds=(fd,), env=env, cwd=home) as peer:
                    try:
                        client.close()
                        peer.stdin.write(b"capabilities\nconnect git-upload-pack\n")
                        peer.stdin.flush()
                        handshake = read_output(peer, len(b"*connect\n\n\n"))
                        peer.stdin.write(payload)
                        peer.stdin.flush()
                        received = bytearray()
                        while len(received) < len(payload):
                            block = server.recv(len(payload) - len(received))
                            if not block:
                                raise RuntimeError("remote-fd closed the socket during transfer")
                            received.extend(block)
                        server.sendall(reply)
                        actual = read_output(peer, len(reply))
                        server.shutdown(socket.SHUT_WR)
                        out, err = peer.communicate(timeout=5)
                        states.append((peer.returncode, handshake + actual + out, err, bytes(received)))
                    finally:
                        if peer.poll() is None:
                            peer.kill()
                            peer.wait()
    return states[0] == states[1], f"{command} git={states[0]!r} ngit={states[1]!r}", command


def fetch_pack_rpc_case(root, branch, rng, ngit, git, home):
    version = rng.choice(["0", "1", "2"])
    env = dict(ENV, HOME=home, GIT_PROTOCOL="version=" + version,
               GIT_USER_AGENT="wire-test")
    server = [git, "upload-pack", "--stateless-rpc"]
    source = os.path.join(root, "repo.git")
    advertisement = run([*server, "--advertise-refs", source], env)
    advertisement.check_returncode()
    target = "refs/heads/" + branch
    use_stdin = rng.choice([False, True])
    mode = rng.choice(["complete", "complete", "incomplete", "bad-packet", "oversized-packet"])
    options = rng.choice([[], ["--keep"], ["--thin"], ["--keep", "--check-self-contained-and-connected"]])
    args = ["fetch-pack", "--stateless-rpc", "--no-progress", *options]
    target_data = (target + "\n").encode("utf-8")
    if use_stdin:
        prefix = f"{len(target_data) + 4:04x}".encode("ascii") + target_data + b"0000"
        args.extend(["--stdin", "unused"])
    else:
        prefix = b""
        args.extend(["unused", target])
    payload = prefix + advertisement.stdout
    ref_path = os.path.join(root, "ref-fetch")
    if mode == "complete":
        first = run([git, *args], env, cwd=ref_path, stdin_data=payload)
        if version == "2":
            listing = run([*server, source], env, stdin_data=first.stdout)
            listing.check_returncode()
            payload += listing.stdout + b"0002"
            exchange = run([git, *args], env, cwd=ref_path, stdin_data=payload)
            request = exchange.stdout[len(first.stdout):]
        else:
            wire = first.stdout
            chunks = []
            while wire[:4] != b"0000":
                size = int(wire[:4], 16)
                chunks.append(wire[4:size])
                wire = wire[size:]
            request = b"".join(chunks)
        pack = run([*server, source], env, stdin_data=request)
        pack.check_returncode()
        payload += pack.stdout + (b"0002" if version == "2" else b"")
    elif mode == "bad-packet":
        payload = prefix + b"what"
    elif mode == "oversized-packet":
        payload = prefix + b"ffff"
    outcomes = []
    for executable, name in ((git, "ref-fetch"), (ngit, "ngit-fetch")):
        path = os.path.join(root, name)
        result = run([executable, *args], env, cwd=path, stdin_data=payload)
        objects = run([git, "cat-file", "--batch-all-objects", "--batch-check"], env, cwd=path)
        objects.check_returncode()
        outcomes.append((result.returncode, result.stdout, result.stderr,
                         objects.stdout, directory_snapshot(path)))
    expected, actual = outcomes
    return (expected == actual, f"fetch-pack RPC version={version} mode={mode} stdin={use_stdin} "
            f"options={options!r} Git={expected[:3]!r} ngit={actual[:3]!r} "
            f"objects_equal={expected[3] == actual[3]} files_equal={expected[4] == actual[4]}",
            "fetch-pack-rpc")


def fetch_pack_progress_case(root, branch, tag, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    flags = rng.choice([[], [], ["--no-progress"], ["--quiet"]])
    config = ["-c", "protocol.version=" + rng.choice(["0", "1", "2"])]
    url = "file://" + os.path.join(root, rng.choice(["work", "repo.git"]))
    requested = rng.choice([None, "refs/heads/" + branch, "refs/tags/" + tag])
    if requested is None:
        flags.append("--all")
    args = [*config, "fetch-pack", *flags, url, *([requested] if requested else [])]
    outcomes = []
    for binary, target in ((git, "ref-fetch"), (ngit, "ngit-fetch")):
        path = os.path.join(root, target)
        result = run([binary, *args], env, cwd=path)
        inventory = run([git, "cat-file", "--batch-all-objects", "--batch-check"], env, cwd=path)
        inventory.check_returncode()
        outcomes.append((result.returncode, result.stdout, result.stderr,
                         inventory.stdout, directory_snapshot(path)))
    expected, actual = outcomes
    return (expected == actual, f"progress options={config + flags!r} requested={requested!r} "
            f"Git={expected[:3]!r} ngit={actual[:3]!r} objects_equal={expected[3] == actual[3]}",
            "fetch-pack-progress")


def rejected_push_pack_case(root, branch, tag, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    mode = rng.choice(["fetch-first", "non-fast-forward", "lease", "rejected-only",
                       "tag-rejected", "delete-only"])
    work = os.path.join(root, "work")
    writer = os.path.join(root, "writer")
    peers = [os.path.join(root, name) for name in ("ref-remote.git", "ngit-remote.git")]

    def checked(*args):
        result = run([git, *args], env)
        result.check_returncode()
        return result.stdout

    old = checked("-C", work, "rev-parse", "HEAD^").strip().decode()
    checked("clone", "-q", os.path.join(root, "repo.git"), writer)
    checked("-C", writer, "commit", "--allow-empty", "-qm", "remote-ahead")
    for peer in peers:
        checked("-C", writer, "push", "-q", peer, "refs/heads/" + branch)
    if mode in ("non-fast-forward", "lease"):
        checked("-C", work, "fetch", "--quiet", peers[0])
    if mode not in ("rejected-only", "delete-only"):
        checked("-C", work, "branch", "accepted", old)
    options = ["--all"]
    refs = []
    if mode == "lease":
        options.append(f"--force-with-lease=refs/heads/{branch}:{old}")
    elif mode == "tag-rejected":
        checked("-C", work, "tag", "--force", tag)
        options, refs = [], ["accepted", "refs/tags/" + tag]
    elif mode == "delete-only":
        for peer in peers:
            checked("-C", peer, "update-ref", "refs/heads/deleted", old)
        options, refs = [], [branch, ":refs/heads/deleted"]
    outcomes = []
    for exe, peer in zip((git, ngit), peers):
        result = run([exe, "-C", work, "push", *options, peer, *refs], env)
        inventory = checked("-C", peer, "cat-file", "--batch-all-objects", "--batch-check")
        outcomes.append((result.returncode, result.stdout,
                         result.stderr.replace(os.fsencode(peer), b"peer.git"),
                         directory_snapshot(peer), inventory))
    expected, actual = outcomes
    return (expected == actual, f"case={mode} Git={expected[:3]!r} ngit={actual[:3]!r} "
            f"refs_equal={expected[3] == actual[3]} objects_equal={expected[4] == actual[4]}",
            "push-rejected-pack")


def signed_push_case(root, branch, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    signer = os.path.join(root, "wire-signer")
    with open(signer, "w", encoding="utf-8") as stream:
        stream.write("""#!/bin/sh
cat >"$WIRE_CERTIFICATE"
if test "$WIRE_SIGNER" = fail; then
    printf 'signer unavailable\n' >&2
    exit 2
fi
printf '%s\n' '-----BEGIN PGP SIGNATURE-----' '' 'd2lyZQ==' '-----END PGP SIGNATURE-----'
printf '%s\n' '[GNUPG:] SIG_CREATED D 22 8 00 1700000000 0000000000000000000000000000000000000000' >&2
""")
    os.chmod(signer, 0o755)
    source = os.path.join(root, "work")
    remote = os.path.join(root, "push.git")
    mode = rng.choice(["signed", "signed", "unsigned", "failure", "dry-run", "unsupported"])
    command = rng.choice(["send-pack", "push"])
    options = ["--signed=if-asked"] if mode == "unsupported" else rng.choice([["--signed"], ["--signed=true"]])
    if mode == "unsigned":
        options.append("--no-signed")
    if mode == "dry-run":
        options.append("--dry-run")
    if rng.choice([False, True]):
        options.extend(["--push-option=one", "--push-option=two"])
    states = []
    for executable, name in ((git, "git"), (ngit, "ngit")):
        shutil.copytree(os.path.join(root, "repo.git"), remote)
        if mode != "unsupported":
            run([git, "config", "receive.certNonceSeed", "wire-seed"], env, cwd=remote).check_returncode()
        certificate = os.path.join(root, name + "-certificate")
        result = run([executable, "-c", "gpg.program=" + signer, command, *options,
                      "--receive-pack=git receive-pack", "../push.git", "HEAD:refs/heads/" + branch],
                     dict(env, WIRE_CERTIFICATE=certificate,
                          WIRE_SIGNER="fail" if mode == "failure" else "ok"), cwd=source)
        body = None
        if os.path.exists(certificate):
            with open(certificate, "rb") as stream:
                body = stream.read()
            body = re.sub(rb"(?m)^(pusher .*>) [0-9]+ ([+-][0-9]{4})$", rb"\1 TIME \2", body)
            body = re.sub(rb"(?m)^nonce [0-9]+-[0-9a-f]+$", b"nonce NONCE", body)
        inventory = run([git, "cat-file", "--batch-all-objects", "--batch-check"], env, cwd=remote)
        inventory.check_returncode()
        states.append(((result.returncode, result.stdout, result.stderr), body,
                       inventory.stdout, directory_snapshot(remote)))
        shutil.rmtree(remote)
    expected, actual = states
    return (expected == actual, f"signed push mode={mode} command={command} options={options!r} "
            f"Git={expected[0]!r} ngit={actual[0]!r} input_equal={expected[1] == actual[1]} "
            f"objects_equal={expected[2] == actual[2]} files_equal={expected[3] == actual[3]}",
            "push-signed")


def shallow_clone_tags_case(root, branch, tag, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    address = (Path(root) / "repo.git").as_uri()
    work = os.path.join(root, "work")
    annotated = tag + "-annotated"
    run([git, "-C", work, "tag", "-a", annotated, "HEAD^", "-m", "first release"],
        env).check_returncode()
    run([git, "-C", work, "push", "--quiet", address, f"HEAD:refs/heads/{branch}",
         f"refs/tags/{annotated}"], env).check_returncode()
    options = rng.choice([["--depth=1"], ["--depth=2"], ["--shallow-since=2000-01-01"],
                          ["--depth=2", "--no-single-branch"], ["--single-branch"]])
    if rng.choice([False, False, True]):
        options = [*options, "--no-tags"]
    outcomes = []
    for executable, name in zip((git, ngit), ("clone-ref", "clone-ngit")):
        client = Path(root) / name
        result = run([executable, "clone", "--quiet", "--no-checkout", *options, address, str(client)], env)
        refs, shallow, objects = b"", b"", {}
        loose_tags = {}
        if result.returncode == 0:
            refs = run([git, "-C", str(client), "for-each-ref", "--format=%(refname) %(objectname)"],
                       env).stdout
            shallow_file = client / ".git" / "shallow"
            if shallow_file.is_file():
                shallow = shallow_file.read_bytes()
            for path in (client / ".git" / "refs" / "tags").rglob("*"):
                if path.is_file():
                    loose_tags[str(path.relative_to(client))] = path.read_bytes()
            objects = object_inventory(ngit, git, str(client), home)
        outcomes.append((result.returncode, result.stdout, result.stderr, refs, shallow, loose_tags, objects))
    expected, actual = outcomes
    return (expected == actual,
            f"shallow clone tags options={options!r} Git={expected[:3]!r} ngit={actual[:3]!r} "
            f"refs_equal={expected[3] == actual[3]} shallow_equal={expected[4] == actual[4]} "
            f"loose_tags_equal={expected[5] == actual[5]} objects_equal={expected[6] == actual[6]}",
            "clone-shallow-tags")


def unsupported_filter_rounds_case(root, branch, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    address = (Path(root) / "repo.git").as_uri()
    clients = [os.path.join(root, name) for name in ("filter-ref", "filter-ngit")]
    depth = ["--depth=1"] if rng.choice([True, False]) else []
    work = os.path.join(root, "work")
    already_current = rng.choice([False, False, True])
    if already_current:
        run([git, "-C", work, "push", "--quiet", address, "HEAD:refs/heads/known-other"],
            env).check_returncode()
        if depth:
            depth.append("--no-single-branch")
    for client in clients:
        run([git, "clone", "--quiet", *depth, address, client], env).check_returncode()
    divergent = not already_current and rng.choice([True, False])
    if divergent:
        run([git, "-C", work, "switch", "--quiet", "--orphan", "unrelated"], env).check_returncode()
        run([git, "-C", work, "commit", "--allow-empty", "-qm", "unrelated"], env).check_returncode()
    if not already_current:
        run([git, "-C", work, "push", "--quiet", address, f"+HEAD:refs/heads/{branch}"],
            env).check_returncode()
    protocol = rng.choice([0, 1] if already_current else [1, 2, 2])
    algorithm = rng.choice(["consecutive", "skipping", "noop"])
    refs = ["--prefetch", "origin"] if already_current else ["origin", branch]
    outcomes = []
    for executable, client in zip((git, ngit), clients):
        result = run([executable, "-c", f"protocol.version={protocol}",
                      "-c", f"fetch.negotiationAlgorithm={algorithm}", "fetch", "-q",
                      "--filter=blob:none", *refs], env, cwd=client)
        outcomes.append((result.returncode, result.stdout, result.stderr,
                         directory_snapshot(client), object_inventory(ngit, git, client, home)))
    expected, actual = outcomes
    return (expected == actual,
            f"unsupported filter protocol={protocol} algorithm={algorithm!r} "
            f"divergent={divergent} shallow={bool(depth)} already_current={already_current} "
            f"Git={expected[:3]!r} ngit={actual[:3]!r} "
            f"files_equal={expected[3] == actual[3]} objects_equal={expected[4] == actual[4]}",
            "fetch-unsupported-filter-rounds")


def upload_v2_ready_case(root, branch, rng, ngit, git, home):
    env = dict(ENV, HOME=home, GIT_PROTOCOL="version=2")
    work = os.path.join(root, "work")
    server = os.path.join(root, "repo.git")
    run([git, "-C", work, "commit", "-qm", "tip", "--allow-empty"], env).check_returncode()
    run([git, "-C", work, "push", "-q", server, f"refs/heads/{branch}"], env).check_returncode()
    tip, base, old, tree = (
        run([git, "-C", work, "rev-parse", rev], env).stdout.strip()
        for rev in ("HEAD", "HEAD^", "HEAD^^", "HEAD^{tree}")
    )
    missing = b"f" * len(tip)
    wants = rng.choice([[tip], [tip], [base, tip], [tree], []])
    haves = rng.choice([[base], [old], [base, old], [missing], [base, missing], []])
    extra = rng.choice([[], [], [b"wait-for-done"], [b"wait-for-done", b"done"]])

    def packet(line):
        return f"{len(line) + 5:04x}".encode() + line + b"\n"

    def prelude(stream):
        position = 0
        while position < len(stream):
            length = int(stream[position:position + 4], 16)
            if length < 4:
                position += 4
                continue
            end = position + length
            if stream[position + 4:end] == b"packfile\n":
                return stream[:end], stream[end + 5:end + 9]
            position = end
        return stream, b""

    request = packet(b"command=fetch") + b"0001"
    request += b"".join(packet(line) for line in (
        [b"no-progress", b"ofs-delta", *extra]
        + [b"want " + oid for oid in wants]
        + [b"have " + oid for oid in haves]))
    request += b"0000"
    outcomes = []
    for executable in (git, ngit):
        result = run([executable, "upload-pack", "--stateless-rpc", server],
                     env, stdin_data=request)
        outcomes.append((result.returncode, prelude(result.stdout), result.stderr))
    expected, actual = outcomes
    return (expected == actual,
            f"v2 readiness wants={wants!r} haves={haves!r} extra={extra!r} "
            f"Git={expected!r} ngit={actual!r}", "upload-pack-v2-ready")


def remote_group_refetch_case(root, branch, rng, ngit, git, home):
    env = dict(ENV, HOME=home, GIT_COMMITTER_DATE="1700000000 +0000")
    primary = (Path(root) / "repo.git").as_uri()
    alternate = (Path(root) / "ref-remote.git").as_uri()
    disabled = rng.choice([[], [], ["--no-auto-maintenance"], ["-c", "gc.autoPackLimit=0"]])
    origins = []
    for name in ("group-ref", "group-ngit"):
        client = os.path.join(root, name)
        for args in (["clone", "--quiet", primary, client],
                     ["-C", client, "remote", "add", "second", alternate],
                     ["-C", client, "config", "remotes.group", "origin second"],
                     ["-C", client, "config", "gc.autoDetach", "false"]):
            result = run([git, *args], env)
            if result.returncode:
                raise RuntimeError(git_stderr(result))
        origins.append(client)
    pushed = run([git, "-C", os.path.join(root, "work"), "push", "--quiet", primary,
                  f"HEAD:refs/heads/{branch}"], env)
    if pushed.returncode:
        raise RuntimeError(git_stderr(pushed))
    remotes = rng.choice([["group"], ["--multiple", "origin", "second"]])
    flags = ["--keep", "--refetch", *remotes]
    if disabled and disabled[0] == "--no-auto-maintenance":
        flags = disabled + flags
        disabled = []
    outcomes = []
    for executable, client in zip((git, ngit), origins):
        result = run([executable, *disabled, "fetch", *flags], env, cwd=client)
        refs = run([git, "for-each-ref"], env, cwd=client)
        reflogs = run([git, "log", "-g", "--all", "--format=%gd %H %gs"], env, cwd=client)
        fetch_head = (Path(client) / ".git" / "FETCH_HEAD").read_bytes()
        outcomes.append((result.returncode, result.stdout, result.stderr,
                         refs.stdout, reflogs.stdout, fetch_head,
                         object_inventory(ngit, git, client, home)))
    expected, actual = outcomes
    return (expected == actual,
            f"group refetch options={disabled + flags!r} Git={expected[:3]!r} ngit={actual[:3]!r} "
            f"refs_equal={expected[3] == actual[3]} reflogs_equal={expected[4] == actual[4]} "
            f"fetch_head_equal={expected[5] == actual[5]} objects_equal={expected[6] == actual[6]}",
            "fetch-group-refetch")


def signed_send_pack_validation_case(root, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    remote = os.path.join(root, "empty.git")
    init = run([git, "init", "--quiet", "--bare", remote], env)
    if init.returncode:
        raise RuntimeError(git_stderr(init))
    marks = rng.choice([["--signed"], ["--signed=if-asked"], ["--signed", "--no-signed"]])
    if rng.choice([False, True]):
        marks.extend(["--helper-status", "--no-helper-status"])
    refs = rng.choice([[":"], ["no-such-source"], [":", "no-such-source"]])
    options = ["--stdin"] if rng.choice([False, True]) else []
    stdin = ("\n".join(refs) + "\n").encode() if options else b""
    outcomes = []
    for executable, name in zip((git, ngit), ("ref-fetch", "ngit-fetch")):
        result = run([executable, "send-pack", *marks, *options, "../empty.git",
                      *([] if options else refs)],
                     env, cwd=os.path.join(root, name), stdin_data=stdin)
        outcomes.append((result.returncode, result.stdout, result.stderr, directory_snapshot(remote),
                         object_inventory(ngit, git, remote, home)))
    expected, actual = outcomes
    return (expected == actual,
            f"signed send-pack options={marks + options!r} refs={refs!r} "
            f"Git={expected[:3]!r} ngit={actual[:3]!r} files_equal={expected[3] == actual[3]} "
            f"objects_equal={expected[4] == actual[4]}",
            "send-pack-signed-validation")


def dry_fetch_order_case(root, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    address = (Path(root) / "repo.git").as_uri()
    clients = [os.path.join(root, name) for name in ("dry-ref", "dry-ngit")]
    depth = ["--depth=1"] if rng.choice([False, True]) else []
    work = os.path.join(root, "work")
    for client in clients:
        clone = run([git, "clone", "--quiet", *depth, address, client], env)
        if clone.returncode:
            raise RuntimeError(git_stderr(clone))
    for refspec in ("HEAD:refs/heads/a-unfetched", "HEAD~:refs/heads/z-existing"):
        pushed = run([git, "-C", work, "push", "--quiet", address, refspec], env)
        if pushed.returncode:
            raise RuntimeError(git_stderr(pushed))
    protocol = rng.choice([0, 1, 2])
    names = rng.choice([["refs/heads/*:refs/up/*"],
                        ["a-unfetched:refs/up/a", "z-existing:refs/up/z"],
                        ["z-existing:refs/up/z", "a-unfetched:refs/up/a"]])
    options = ["--porcelain"] if rng.choice([False, True]) else []
    outcomes = []
    for executable, client in zip((git, ngit), clients):
        result = run([executable, "-C", client, "-c", f"protocol.version={protocol}",
                      "fetch", "--dry-run", *options, "origin", *names], env)
        outcomes.append((result.returncode, result.stdout, result.stderr,
                         directory_snapshot(client), object_inventory(ngit, git, client, home)))
    expected, actual = outcomes
    return (expected == actual,
            f"dry-run fetch depth={depth!r} protocol={protocol} refs={names!r} "
            f"Git={expected[:3]!r} ngit={actual[:3]!r} files_equal={expected[3] == actual[3]} "
            f"objects_equal={expected[4] == actual[4]}",
            "fetch-dry-order")


def mapped_ipv6_transport_case(root, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    with socket.socket() as probe:
        probe.bind(("127.0.0.1", 0))
        port = probe.getsockname()[1]
    host = rng.choice(["::ffff:127.0.0.1", "::ffff:7f00:1"])
    address = f"git://[{host}]:{port}/repo.git"
    server = subprocess.Popen(
        [git, "daemon", "--listen=127.0.0.1", f"--port={port}",
         f"--base-path={root}", "--export-all", "--enable=receive-pack"],
        env=env, stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    try:
        if not listener_ready(port, server):
            raise RuntimeError("IPv4 loopback listener did not start")
        protocol = rng.choice(["0", "1", "2"])
        command = rng.choice(["ls-remote", "clone", "fetch", "push"])
        family = rng.choice([[], ["-4"], ["-6"]]) if command != "ls-remote" else []
        states = []
        for executable, label in ((git, "ref"), (ngit, "ngit")):
            cwd = root
            if command == "ls-remote":
                options = ["--symref", address]
            elif command == "clone":
                cwd = os.path.join(root, label + "-clone")
                os.mkdir(cwd)
                options = ["-q", *family, address, "checkout"]
            elif command == "fetch":
                cwd = os.path.join(root, label + "-fetch")
                options = [*family, address, "HEAD"]
            else:
                cwd = os.path.join(root, "work")
                options = ["--dry-run", *family, address, "HEAD:refs/heads/ipv6-probe"]
            result = run([executable, "-c", f"protocol.version={protocol}", command, *options], env, cwd=cwd)
            states.append((result.returncode, result.stdout, result.stderr))
        expected, actual = states
        return (expected == actual,
                f"IPv4-mapped {command} protocol={protocol} family={family!r} "
                f"Git={expected!r} ngit={actual!r}", "git-mapped-ipv6")
    finally:
        server.terminate()
        server.wait(timeout=5)


def skipping_negotiator_case(root, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    server = os.path.join(root, "repo.git")
    address = "file://" + server
    repo = os.path.join(root, "ref-fetch")
    tree = run([git, "-C", server, "rev-parse", "HEAD^{tree}"], env).stdout.strip().decode()
    date = 1700000300

    def commit(*parents):
        nonlocal date
        date += 1
        dates = dict(env, GIT_AUTHOR_DATE=f"{date} +0000", GIT_COMMITTER_DATE=f"{date} +0000")
        argv = ["-C", server, "commit-tree", tree, "-m", str(date)]
        for parent in parents:
            argv.extend(["-p", parent])
        result = run([git, *argv], dates)
        result.check_returncode()
        return result.stdout.strip().decode()

    def chain(parent, count):
        history = []
        for _ in range(count):
            parent = commit(parent)
            history.append(parent)
        return history

    start = commit()
    trunk = chain(start, rng.randrange(8, 16))
    left = chain(trunk[-1], rng.randrange(5, 12))
    right = chain(rng.choice([trunk[-1], trunk[-3]]), rng.randrange(5, 12))
    tip = chain(commit(left[-1], right[-1]), rng.randrange(1, 6))[-1]
    run([git, "-C", server, "update-ref", "refs/heads/negotiation", tip], env).check_returncode()
    run([git, "-C", repo, "fetch", "-q", address, "refs/heads/negotiation"], env).check_returncode()
    tips = [tip, *rng.sample(left + right + trunk, rng.randrange(3))]
    settings = rng.choice([
        ["-c", "fetch.negotiationAlgorithm=skipping"],
        ["-c", "feature.experimental=true", "-c", "fetch.negotiationAlgorithm=default"],
    ])
    args = ["-C", repo, "-c", "protocol.version=2", *settings, "fetch", "--negotiate-only",
            "--upload-pack=git-upload-pack", *(f"--negotiation-tip={oid}" for oid in tips), address]
    states = []
    for executable in (git, ngit):
        result = run([executable, *args], dict(env, GIT_TRACE_PACKET="1"))
        haves = re.findall(rb"upload-pack< have ([0-9a-f]+)", result.stderr)
        errors = b"".join(line for line in result.stderr.splitlines(keepends=True) if b"packet:" not in line)
        states.append((result.returncode, result.stdout, errors, haves))
    expected, actual = states
    return (expected == actual,
            f"skipping tips={tips!r} settings={settings!r} Git={expected!r} ngit={actual!r}",
            "fetch-skipping-negotiator")


def noop_negotiator_case(root, branch, rng, ngit, git, home):
    protocol = rng.choice(["0", "1", "2"])
    algorithm = rng.choice(["noop", "NoOp", "", "unknown"])
    negotiate = protocol == "2" and rng.choice([True, False])
    env = dict(ENV, HOME=home)
    server = os.path.join(root, "repo.git")
    address = "file://" + server
    work = os.path.join(root, "work")
    clients = [os.path.join(root, name) for name in ("old-reference", "old-native")]
    for repo in clients:
        run([git, "clone", "-q", address, repo], env).check_returncode()
    run([git, "-C", work, "push", "-q", server, f"refs/heads/{branch}"], env).check_returncode()
    mode = ["--negotiate-only", "--negotiation-tip=HEAD"] if negotiate else []
    args = ["-c", f"protocol.version={protocol}", "-c", f"fetch.negotiationAlgorithm={algorithm}",
            "fetch", "--upload-pack=git-upload-pack", *mode, "origin"]
    states = []
    for executable, repo in zip((git, ngit), clients):
        trace = repo + ".trace"
        result = run([executable, "-C", repo, *args], dict(env, GIT_TRACE_PACKET=trace))
        wire = open(trace, "rb").read() if os.path.exists(trace) else b""
        haves = re.findall(rb"upload-pack< have ([0-9a-f]+)", wire)
        states.append((result.returncode, result.stdout, result.stderr, haves, directory_snapshot(repo)))
    expected, actual = states
    return (expected == actual,
            f"noop fetch protocol={protocol} algorithm={algorithm!r} mode={mode!r} "
            f"Git={expected[:4]!r} ngit={actual[:4]!r} files_equal={expected[4] == actual[4]}",
            "fetch-noop-negotiator")


def upload_archive_case(root, branch, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    server = os.path.join(root, "repo.git")
    work = os.path.join(root, "work")
    run([git, "-C", work, "push", "-q", server, f"refs/heads/{branch}"], env).check_returncode()
    options = rng.choice([
        ["HEAD"], [branch, "file"], ["--list"], ["--prefix=café/", "HEAD"],
        ["--format=tar", "HEAD"], ["--worktree-attributes", "HEAD"],
        ["--format=unknown", "HEAD"], ["missing"], ["HEAD^"], ["-h"],
    ])
    records = [("argument " + arg + "\n").encode() for arg in options]
    data = b"".join(f"{len(record) + 4:04x}".encode() + record for record in records) + b"0000"
    states = []
    for executable in (git, ngit):
        before = snapshot(root)
        result = run([executable, "upload-archive", server], env, stdin_data=data)
        states.append((result.returncode, result.stdout, result.stderr, before == snapshot(root)))
    expected, actual = states
    return (expected == actual,
            f"archive options={options!r}, Git={expected[0]} ngit={actual[0]} "
            f"stdout_equal={expected[1] == actual[1]} stderr_equal={expected[2] == actual[2]} "
            f"files_equal={expected[3] == actual[3]}", "upload-archive")


def empty_upload_advertisement_case(root, rng, ngit, git, home):
    version = rng.choice(["0", "1", "2"])
    fmt = rng.choice(["sha1", "sha256"])
    agent = rng.choice(["", "wire/1", " two words ", "café"])
    mode = rng.choice([[], ["--advertise-refs"], ["--stateless-rpc"]])
    env = dict(ENV, HOME=home, GIT_PROTOCOL="version=" + version, GIT_USER_AGENT=agent)
    repo = os.path.join(root, "bare-empty")
    run([git, "init", "--quiet", "--bare", "--object-format=" + fmt, repo], env).check_returncode()
    if rng.choice([True, False]):
        for option in ("uploadpack.allowFilter", "uploadpack.allowAnySHA1InWant"):
            run([git, "-C", repo, "config", option, "true"], env).check_returncode()
    states = []
    for executable in (git, ngit):
        result = run([executable, "upload-pack", *mode, repo], env, stdin_data=b"")
        states.append((result.returncode, result.stdout, result.stderr))
    expected, actual = states
    return (expected == actual,
            f"empty upload {fmt} protocol={version} mode={mode!r} agent={agent!r} "
            f"Git={expected!r} ngit={actual!r}", "upload-pack-empty-advertisement")


def legacy_upload_acks_case(root, branch, rng, ngit, git, home):
    work = os.path.join(root, "work")
    server = os.path.join(root, "repo.git")
    version = rng.choice(["0", "1"])
    env = dict(ENV, HOME=home, GIT_PROTOCOL="version=" + version)
    run([git, "-C", work, "commit", "-qm", "latest", "--allow-empty"], env).check_returncode()
    run([git, "-C", work, "push", "-q", server, f"refs/heads/{branch}"], env).check_returncode()
    tip, base, ancestor = (
        run([git, "-C", work, "rev-parse", name], env).stdout.strip()
        for name in ("HEAD", "HEAD^", "HEAD^^")
    )
    missing = b"f" * len(tip)
    stateless = rng.choice([True, False])
    capability = rng.choice([b"", b" multi_ack", b" multi_ack_detailed"])
    if stateless and rng.choice([True, False]):
        capability = b" multi_ack_detailed no-done"
    rounds = rng.choice([
        [[base, ancestor]], [[base, missing]], [[missing, base]], [[base, base], []],
        [[base], [missing, ancestor], []], [[missing], []], [],
    ])
    if stateless:
        rounds = rounds[:1] or [[]]

    def packet(line):
        return f"{len(line) + 5:04x}".encode() + line + b"\n"
    request = packet(b"want " + tip + capability + b" no-progress") + b"0000"
    for group in rounds:
        request += b"".join(packet(b"have " + oid) for oid in group) + b"0000"
    if not stateless:
        request += packet(b"done")
    options = ["--stateless-rpc"] if stateless else []
    states = []
    for executable, name in ((git, "ref-fetch"), (ngit, "ngit-fetch")):
        result = run([executable, "upload-pack", *options, server], env, stdin_data=request)
        stream = result.stdout
        pos = 0
        if not stateless:
            while pos + 4 <= len(stream):
                length = int(stream[pos:pos + 4], 16)
                pos += length or 4
                if length == 0:
                    break
        acknowledgments, separator, pack = stream[pos:].partition(b"PACK")
        inventory = None
        if separator:
            repo = os.path.join(root, name)
            run([git, "-C", repo, "index-pack", "--stdin"], env,
                stdin_data=separator + pack).check_returncode()
            inventory = run([git, "-C", repo, "cat-file", "--batch-all-objects", "--batch-check"],
                            env).stdout
        states.append((result.returncode, result.stderr, acknowledgments, inventory))
    expected, actual = states
    return (expected == actual,
            f"legacy ACK protocol={version} stateless={stateless} mode={capability!r} rounds={rounds!r} "
            f"Git={expected!r} ngit={actual!r}", "upload-pack-legacy-acks")


def ext_tag_backfill_case(root, branch, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    bare = os.path.join(root, "repo.git")
    work = os.path.join(root, "work")
    paths = [os.path.join(root, name) for name in ("shallow-reference", "shallow-native")]
    for path in paths:
        run([git, "clone", "-q", "--depth=1", "file://" + bare, path], env).check_returncode()
        run([git, "-C", path, "remote", "set-url", "origin", f"ext::git %s {bare}"], env).check_returncode()
        run([git, "-C", path, "config", "protocol.ext.allow", "always"], env).check_returncode()
    run([git, "-C", work, "tag", "-am", "middle", "between"], env).check_returncode()
    run([git, "-C", work, "commit", "-qm", "latest", "--allow-empty"], env).check_returncode()
    run([git, "-C", work, "push", "-q", bare, f"refs/heads/{branch}", "refs/tags/between"],
        env).check_returncode()
    flags = rng.choice([[], ["--depth=3"], ["--deepen=1"], ["--shallow-since=1970-01-02"]])
    states = []
    for executable, repo in zip((git, ngit), paths):
        result = run([executable, "-C", repo, "fetch", *flags, "origin"], env)
        states.append((result.returncode, result.stdout, result.stderr, directory_snapshot(repo)))
    expected, actual = states
    return (expected == actual,
            f"ext tag backfill flags={flags!r} Git={expected[:3]!r} ngit={actual[:3]!r} "
            f"files_equal={expected[3] == actual[3]}", "ext-tag-backfill")


def fetch_prune_failure_case(root, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    address = "file://" + os.path.join(root, "repo.git")
    protocol = rng.choice(["0", "1", "2"])
    mode = rng.choice([[], ["--atomic"], ["--dry-run"], ["--porcelain"], ["--quiet"]])
    invalid = rng.choice([True, False])
    args = ["-c", f"protocol.version={protocol}", "fetch", "--prune", "--prune-tags", *mode]
    if invalid:
        args.append("--shallow-exclude=missing")
    states = []
    for executable, name in ((git, "ref-fetch"), (ngit, "ngit-fetch")):
        repo = os.path.join(root, name)
        run([git, "-C", repo, "remote", "add", "origin", address], env).check_returncode()
        run([git, "-C", repo, "fetch", "--quiet", "--no-tags", "origin"], env).check_returncode()
        run([git, "-C", repo, "tag", "stale", "FETCH_HEAD"], env).check_returncode()
        result = run([executable, *args, "origin"], env, cwd=repo)
        objects = run([git, "-C", repo, "cat-file", "--batch-all-objects", "--batch-check"], env)
        objects.check_returncode()
        states.append((result.returncode, result.stdout, result.stderr, directory_snapshot(repo),
                       objects.stdout))
    expected, actual = states
    return (expected == actual,
            f"fetch prune {args!r}: Git={expected[:3]!r} ngit={actual[:3]!r} "
            f"files_equal={expected[3] == actual[3]} objects_equal={expected[4] == actual[4]}",
            "fetch-prune-failure")


def fetch_pack_unmatched_case(root, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    repo = os.path.join(root, "ref-fetch")
    address = "file://" + os.path.join(root, "repo.git")
    protocol = rng.choice(["0", "1", "2"])
    incomplete = rng.choice([True, False])
    if not incomplete:
        run([git, "-C", repo, "fetch", "--quiet", address, "HEAD"], env).check_returncode()
        run([git, "-C", repo, "update-ref", "refs/heads/local", "FETCH_HEAD"], env).check_returncode()
    args = ["-C", repo, "-c", f"protocol.version={protocol}", "fetch-pack", "-v",
            "--upload-pack=git-upload-pack", address, "missing/ref"]
    states = []
    for executable in (git, ngit):
        result = run([executable, *args], env)
        states.append((result.returncode, result.stdout, result.stderr))
    expected, actual = states
    return (expected == actual,
            f"verbose unmatched fetch-pack protocol={protocol} incomplete={incomplete} "
            f"Git={expected!r} ngit={actual!r}", "fetch-pack-unmatched")


def fetch_stdin_case(root, branch, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    address = "file://" + os.path.join(root, "repo.git")
    protocol = rng.choice(["0", "1", "2"])
    prune = rng.choice(["true", "false"])
    flags = rng.choice([[], ["--prune"], ["--prune-tags"], ["--no-prune-tags"]])
    endings = rng.choice([b"\n", b"\r\n"])
    refspecs = rng.choice([
        [b"+refs/heads/*:refs/remotes/origin/*"],
        [f"refs/heads/{branch}".encode(), b"refs/tags/*:refs/tags/*"],
        [],
    ])
    cli = rng.choice([[], [f"refs/heads/{branch}"]])
    payload = endings.join(refspecs) + (endings if refspecs else b"")
    args = ["-c", f"protocol.version={protocol}", "-c", f"fetch.pruneTags={prune}",
            "fetch", "--stdin", *flags, address, *cli]
    states = []
    for executable, name in ((git, "ref-fetch"), (ngit, "ngit-fetch")):
        repo = os.path.join(root, name)
        result = run([executable, *args], env, cwd=repo, stdin_data=payload)
        states.append((result.returncode, result.stdout, result.stderr, directory_snapshot(repo)))
    expected, actual = states
    return (expected == actual,
            f"fetch stdin options={args!r} input={payload!r} Git={expected[:3]!r} ngit={actual[:3]!r} "
            f"files_equal={expected[3] == actual[3]}", "fetch-stdin-prune")


def upload_pack_stateless_case(root, branch, rng, ngit, git, home):
    env = dict(ENV, HOME=home, GIT_PROTOCOL="version=2", GIT_USER_AGENT="ngit/2.47.3")
    repo = os.path.join(root, "repo.git")
    for setting in ("transfer.advertiseObjectInfo", "uploadpack.advertiseBundleURIs"):
        run([git, "-C", repo, "config", setting, "true"], env).check_returncode()
    oid = run([git, "-C", repo, "rev-parse", f"refs/heads/{branch}"], env).stdout.strip()
    operation = rng.choice(["ls-refs", "object-info", "bundle-uri"])
    def packet(data):
        return f"{len(data) + 5:04x}".encode() + data + b"\n"
    def request(command, arguments):
        return packet(b"command=" + command.encode()) + b"0001" + b"".join(
            packet(data) for data in arguments) + b"0000"
    arguments = {
        "ls-refs": [b"symrefs", b"peel", b"ref-prefix refs/heads/"],
        "object-info": [b"size", b"oid " + oid],
        "bundle-uri": [],
    }
    mode = rng.choice(["--stateless-rpc", "--stateless", "--advertise-refs", "--no-stateless-rpc"])
    payload = b"" if mode == "--advertise-refs" else request(operation, arguments[operation])
    if payload and rng.choice([True, False]):
        payload += request("ls-refs", [b"symrefs"])
    states = []
    for executable in (git, ngit):
        before = snapshot(root)
        result = run([executable, "upload-pack", mode, repo], env, stdin_data=payload)
        states.append((result.returncode, result.stdout, result.stderr, before == snapshot(root)))
    expected, actual = states
    return (expected == actual,
            f"upload-pack {mode} command={operation} request={payload!r} "
            f"Git={expected!r} ngit={actual!r}", "upload-pack-stateless")


def fetch_storage_case(root, branch, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    mode = rng.choice([[], ["--keep"], ["--keep", "--no-keep"]])
    limit = rng.choice([1, 2, 4, 100])
    reverse = rng.choice(["true", "false"])
    args = ["-c", f"fetch.unpackLimit={limit}", "-c", f"pack.writeReverseIndex={reverse}",
            "fetch", *mode, "../repo.git", f"refs/heads/{branch}"]
    states = []
    for executable, name in ((git, "ref-fetch"), (ngit, "ngit-fetch")):
        repo = os.path.join(root, name)
        result = run([executable, *args], env, cwd=repo)
        objects = os.path.join(repo, ".git", "objects")
        storage = sorted(re.sub(r"pack-[0-9a-f]+", "pack", os.path.relpath(os.path.join(path, file), objects))
                         for path, _, files in os.walk(objects) for file in files)
        inventory = run([git, "-C", repo, "cat-file", "--batch-all-objects", "--batch-check"], env)
        inventory.check_returncode()
        states.append((result.returncode, result.stdout, result.stderr, storage,
                       inventory.stdout, directory_snapshot(repo)))
    expected, actual = states
    return (expected == actual,
            f"fetch storage args={args!r} Git={expected[:4]!r} ngit={actual[:4]!r} "
            f"objects_equal={expected[4] == actual[4]} files_equal={expected[5] == actual[5]}",
            "fetch-storage")


def push_default_case(root, branch, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    work = os.path.join(root, "work")
    upstreams = rng.choice([[], [branch], ["other-branch"], [branch, "other-branch"]])
    configured = rng.choice([True, False])
    mode = rng.choice([None, "nothing", "matching", "current", "upstream", "simple"])
    auto = rng.choice(["true", "false"])
    target = rng.choice([None, "origin", "../repo.git", "../empty.git", "../missing", ""])
    configs = [("remote.origin.url", "../repo.git")] if configured else []
    if upstreams:
        configs.append((f"branch.{branch}.remote", "origin"))
        configs.extend((f"branch.{branch}.merge", f"refs/heads/{branch_name}")
                       for branch_name in upstreams)
    for key, value in configs:
        result = run([git, "-C", work, "config", "--add", key, value], env)
        if result.returncode:
            raise RuntimeError(result.stderr)
    config = ["-c", f"push.autoSetupRemote={auto}"]
    if mode is not None:
        config.extend(["-c", f"push.default={mode}"])
    if target == "../empty.git":
        run([git, "init", "--bare", "--quiet", os.path.join(root, "empty.git")], env).check_returncode()
    family = rng.choice([[], ["-4"], ["--ipv4"]])
    args = ["-C", work, *config, "push", "--dry-run", *family]
    if target is not None:
        args.extend(["--", target])
    states = []
    for executable in (git, ngit):
        result = run([executable, *args], env)
        states.append((result.returncode, result.stdout, result.stderr))
    expected, actual = states
    return (expected == actual,
            f"mode={mode!r} upstreams={upstreams!r} configured={configured} "
            f"auto={auto} target={target!r} family={family!r} "
            f"Git={expected!r} ngit={actual!r}", "push-default")


def push_negotiation_case(root, branch, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    source = os.path.join(root, "work")
    remote = os.path.join(root, "push.git")
    version = rng.choice(["0", "1", "2"])
    mode = rng.choice(["update", "dry-run", "up-to-date", "deletion", "missing-source"])
    command = rng.choice(["send-pack", "push"])
    flags = ["--dry-run"] if mode == "dry-run" else []
    target = "refs/heads/" + branch
    refspec = {"deletion": ":" + target, "up-to-date": "HEAD^:" + target,
               "missing-source": "missing:" + target}.get(mode, "HEAD:" + target)
    args = ["-c", "push.negotiate=true", "-c", "protocol.version=" + version,
            command, *flags, "../push.git", refspec]
    states = []
    for executable in (git, ngit):
        shutil.copytree(os.path.join(root, "repo.git"), remote)
        result = run([executable, *args], env, cwd=source)
        inventory = run([git, "cat-file", "--batch-all-objects", "--batch-check"], env, cwd=remote)
        inventory.check_returncode()
        states.append(((result.returncode, result.stdout, result.stderr),
                       inventory.stdout, directory_snapshot(remote)))
        shutil.rmtree(remote)
    expected, actual = states
    return (expected == actual, f"push negotiation version={version} mode={mode} command={command} "
            f"Git={expected[0]!r} ngit={actual[0]!r} objects_equal={expected[1] == actual[1]} "
            f"files_equal={expected[2] == actual[2]}", "push-negotiation")


def remote_fetch_jobs_case(root, rng, ngit, git, home):
    env = dict(ENV, HOME=home, WIRE_GIT=git)
    helper = os.path.join(root, "worker")
    with open(helper, "w", encoding="utf-8") as stream:
        stream.write("""#!/bin/sh
case "$2" in
one)
    touch "$WIRE_SYNC/one"
    remaining=300
    until test -f "$WIRE_SYNC/three"; do
        remaining=$((remaining - 1))
        test "$remaining" -gt 0 || exit 88
        sleep .01
    done
    touch "$WIRE_SYNC/witness"
    ;;
three) touch "$WIRE_SYNC/three" ;;
esac
exec "$WIRE_GIT" upload-pack "$1"
""")
    os.chmod(helper, 0o755)
    remotes = ("one", "two", "three")
    barrier = rng.choice([False, True])
    quiet = barrier or rng.choice([False, True])
    jobs = rng.choice(["0", "2"]) if barrier else rng.choice(["1", "2"])
    values = {}
    for remote in remotes:
        source = os.path.join(root, remote + ".git")
        if barrier or remote != "two":
            shutil.copytree(os.path.join(root, "repo.git"), source)
        values[remote] = f"ext::{helper} {source} {remote}" if barrier else source
    states = []
    for executable, folder in ((git, "ref-fetch"), (ngit, "ngit-fetch")):
        path = os.path.join(root, folder)
        sync = os.path.join(root, folder + "-sync")
        os.mkdir(sync)
        run([git, "config", "protocol.ext.allow", "always"], env, cwd=path).check_returncode()
        for remote in remotes:
            run([git, "remote", "add", remote, values[remote]], env, cwd=path).check_returncode()
        args = ["fetch", "--multiple", "--jobs=" + jobs, "--no-tags", "--no-write-fetch-head"]
        if quiet:
            args.append("--quiet")
        result = run([executable, *args, *remotes], dict(env, WIRE_SYNC=sync), cwd=path)
        witness = os.path.exists(os.path.join(sync, "witness"))
        states.append(((result.returncode, result.stdout, result.stderr), directory_snapshot(path), witness))
    expected, actual = states
    return (expected == actual and (not barrier or actual[2]),
            f"fetch jobs={jobs} quiet={quiet} barrier={barrier} witness={actual[2]} "
            f"Git={expected[0]!r} ngit={actual[0]!r} files_equal={expected[1] == actual[1]}",
            "fetch-remote-jobs")


def fetch_refmap_case(root, branch, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    url = "file://" + os.path.join(root, "repo.git")
    version = rng.choice(["0", "1", "2"])
    value = rng.choice(["", "HEAD", branch, "refs/heads/" + branch,
                        "HEAD:refs/heads/saved", "none:refs/heads/other"])
    source = rng.choice(["HEAD", "+HEAD", branch, "refs/heads/" + branch,
                         branch + ":refs/heads/saved"])
    args = ["-c", "protocol.version=" + version, "fetch", "--no-tags"]
    if rng.choice([False, True]):
        args.append("--porcelain")
    args.extend(["--refmap=" + value, "origin", source])
    states = []
    for executable, folder in ((git, "ref-fetch"), (ngit, "ngit-fetch")):
        path = os.path.join(root, folder)
        run([git, "remote", "add", "origin", url], env, cwd=path).check_returncode()
        result = run([executable, *args], env, cwd=path)
        states.append(((result.returncode, result.stdout, result.stderr), directory_snapshot(path)))
    expected, actual = states
    return (expected == actual, f"fetch refmap arguments={args!r} "
            f"Git={expected[0]!r} ngit={actual[0]!r} files_equal={expected[1] == actual[1]}",
            "fetch-refmap")


def fetch_exclusion_case(root, branch, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    version = rng.choice(["0", "1", "2"])
    source = os.path.join(root, "work")
    run([git, "branch", "ambiguous", "HEAD^"], env, cwd=source).check_returncode()
    run([git, "tag", "ambiguous", "HEAD^"], env, cwd=source).check_returncode()
    mode = rng.choice(["missing-ref", "ambiguous", "qualified", "missing-exclusion"])
    name = {"missing-ref": "refs/tags/ambiguous", "ambiguous": "ambiguous",
            "qualified": "refs/tags/ambiguous", "missing-exclusion": "absent"}[mode]
    ref = "absent" if mode == "missing-ref" else branch
    append = rng.choice([False, True])
    existing = rng.choice([False, True])
    args = ["-c", "protocol.version=" + version, "fetch", "--shallow-exclude=" + name]
    if append:
        args.append("--append")
    args.extend(["file://" + source, ref])
    states = []
    for executable, folder in ((git, "ref-fetch"), (ngit, "ngit-fetch")):
        path = os.path.join(root, folder)
        if existing:
            fetch_head = os.path.join(path, ".git", "FETCH_HEAD")
            with open(fetch_head, "wb") as stream:
                stream.write(b"previous fetch data\n")
        result = run([executable, *args], env, cwd=path)
        inventory = run([git, "cat-file", "--batch-all-objects", "--batch-check"], env, cwd=path)
        inventory.check_returncode()
        states.append(((result.returncode, result.stdout, result.stderr),
                       inventory.stdout, directory_snapshot(path)))
    expected, actual = states
    return (expected == actual, f"fetch exclusion version={version} case={mode} "
            f"append={append} existing={existing} Git={expected[0]!r} ngit={actual[0]!r} "
            f"objects_equal={expected[1] == actual[1]} files_equal={expected[2] == actual[2]}",
            "fetch-shallow-exclude")


def shallow_push_case(root, branch, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    source = os.path.join(root, "work")
    caller = os.path.join(root, "shallow")
    remote = os.path.join(root, "push.git")
    ref = "refs/heads/" + branch
    run([git, "clone", "--quiet", "--depth=1", "file://" + source, caller], env).check_returncode()
    run([git, "commit", "--quiet", "--allow-empty", "-m", "shallow update"],
        env, cwd=caller).check_returncode()
    have = rng.choice(["empty", "parent", "complete"])
    allow = rng.choice([False, True])
    flags = rng.choice([[], ["--atomic"], ["--dry-run"], ["--force"]])
    states = []
    for executable in (git, ngit):
        run([git, "init", "--quiet", "--bare", "--initial-branch=" + branch, remote],
            env).check_returncode()
        run([git, "config", "receive.shallowUpdate", str(allow).lower()], env,
            cwd=remote).check_returncode()
        if have != "empty":
            tip = "HEAD^" if have == "parent" else "HEAD"
            run([git, "push", "--quiet", remote, tip + ":" + ref], env,
                cwd=source).check_returncode()
        result = run([executable, "push", *flags, "../push.git", "HEAD:" + ref], env, cwd=caller)
        inventory = run([git, "cat-file", "--batch-all-objects", "--batch-check"], env, cwd=remote)
        inventory.check_returncode()
        states.append(((result.returncode, result.stdout, result.stderr),
                       inventory.stdout, directory_snapshot(remote)))
        shutil.rmtree(remote)
    expected, actual = states
    return (expected == actual, f"shallow push receiver={have} allow={allow} flags={flags!r} "
            f"Git={expected[0]!r} ngit={actual[0]!r} objects_equal={expected[1] == actual[1]} "
            f"files_equal={expected[2] == actual[2]}", "push-shallow")


def max_push_input_case(root, branch, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    source = os.path.join(root, "work")
    remote = os.path.join(root, "push.git")
    max_size = rng.choice(["1", "32", "80", "100", "64k"])
    unpack = rng.choice(["0", "1", "100"])
    limit_config = rng.choice(["receive.unpackLimit", "transfer.unpackLimit"])
    command = rng.choice(["push", "send-pack"])
    states = []
    for executable in (git, ngit):
        shutil.copytree(os.path.join(root, "repo.git"), remote)
        run([git, "config", "receive.maxInputSize", max_size], env, cwd=remote).check_returncode()
        run([git, "config", limit_config, unpack], env, cwd=remote).check_returncode()
        result = run([executable, command, "../push.git", "HEAD:refs/heads/" + branch], env, cwd=source)
        inventory = run([git, "cat-file", "--batch-all-objects", "--batch-check"], env, cwd=remote)
        inventory.check_returncode()
        pack_files = sorted(os.listdir(os.path.join(remote, "objects", "pack")))
        states.append(((result.returncode, result.stdout, result.stderr),
                       inventory.stdout, pack_files, directory_snapshot(remote)))
        shutil.rmtree(remote)
    expected, actual = states
    return (expected == actual, f"push limit={max_size} {limit_config}={unpack} command={command} "
            f"Git={expected[0]!r} ngit={actual[0]!r} objects_equal={expected[1] == actual[1]} "
            f"packs_equal={expected[2] == actual[2]} files_equal={expected[3] == actual[3]}",
            "push-max-input")


def empty_bundle_fetch_case(root, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    parallel = rng.choice([False, True])
    porcelain = rng.choice([False, True])
    address = "file://" + os.path.join(root, "repo.git")
    args = ["fetch"]
    if parallel:
        # These remotes share their tag namespace and do not need FETCH_HEAD.
        # Test the child's bundle configuration independently of ref races.
        args.extend(["--multiple", "--jobs=2", "--no-tags", "--no-write-fetch-head"])
    if porcelain:
        args.append("--porcelain")
    args.extend(["origin", "second"] if parallel else ["origin"])
    states = []
    for executable, name in ((git, "ref-fetch"), (ngit, "ngit-fetch")):
        path = os.path.join(root, name)
        run([git, "remote", "add", "origin", address], env, cwd=path).check_returncode()
        run([git, "remote", "add", "second", address], env, cwd=path).check_returncode()
        run([git, "config", "fetch.bundleURI", ""], env, cwd=path).check_returncode()
        result = run([executable, *args], env, cwd=path)
        inventory = run([git, "cat-file", "--batch-all-objects", "--batch-check"], env, cwd=path)
        inventory.check_returncode()
        states.append(((result.returncode, result.stdout, result.stderr),
                       inventory.stdout, directory_snapshot(path)))
    expected, actual = states
    return (expected == actual, f"empty bundle URI arguments={args!r} "
            f"Git={expected[0]!r} ngit={actual[0]!r} objects_equal={expected[1] == actual[1]} "
            f"files_equal={expected[2] == actual[2]}", "fetch-empty-bundle")


def prefetch_display_case(root, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    protocol = rng.choice(["0", "1", "2"])
    address = "file://" + os.path.join(root, "repo.git")
    flags = rng.choice([[], ["-v"], ["--porcelain"], ["--prune"], ["--set-upstream"],
                        ["--no-tags"], ["--dry-run"]])
    already_fetched = rng.choice([False, True])
    states = []
    for executable, name in ((git, "ref-fetch"), (ngit, "ngit-fetch")):
        path = os.path.join(root, name)
        run([git, "remote", "add", "origin", address], env, cwd=path).check_returncode()
        if already_fetched:
            run([git, "fetch", "--quiet", "--prefetch", "origin"], env, cwd=path).check_returncode()
        result = run([executable, "-c", "protocol.version=" + protocol,
                      "fetch", "--prefetch", *flags, "origin"], env, cwd=path)
        states.append(((result.returncode, result.stdout, result.stderr), directory_snapshot(path)))
    expected, actual = states
    return (expected == actual, f"prefetch display protocol={protocol} options={flags!r} "
            f"existing={already_fetched} Git={expected[0]!r} ngit={actual[0]!r} "
            f"files_equal={expected[1] == actual[1]}", "prefetch-display")


def refetch_maintenance_case(root, branch, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    upstream = os.path.join(root, "repo.git")
    run([git, "-C", upstream, "config", "uploadpack.allowFilter", "true"], env).check_returncode()
    mode = rng.choice(["default", "no-maintenance", "last-option", "no-pack-gc",
                       "no-auto-gc", "no-gc-task", "no-auto", "dry-run", "single-pack"])
    config = ["-c", "gc.autoDetach=false", "-c", "gc.reflogExpire=all"]
    args = ["fetch", "--quiet", "--refetch"]
    if mode != "single-pack":
        args.append("--filter=blob:none")
    if mode == "last-option":
        args.extend(["--no-auto-gc", "--auto-maintenance"])
    if mode == "no-maintenance":
        args.append("--no-auto-maintenance")
    if mode == "dry-run":
        args.append("--dry-run")
    setting = {"no-pack-gc": "gc.autoPackLimit=0", "no-auto-gc": "gc.auto=0",
               "no-gc-task": "maintenance.gc.enabled=false",
               "no-auto": "maintenance.auto=false"}.get(mode)
    if setting:
        config.extend(["-c", setting])
    states = []
    for executable, name in ((git, "ref-fetch"), (ngit, "ngit-fetch")):
        repo = os.path.join(root, name)
        run([git, "-C", repo, "remote", "add", "origin", "file://" + upstream], env).check_returncode()
        run([git, "-C", repo, "fetch", "--quiet", "origin"], env).check_returncode()
        run([git, "-C", repo, "branch", "saved", "origin/" + branch], env).check_returncode()
        run([git, "-C", repo, "repack", "-adq"], env).check_returncode()
        result = run([executable, "-C", repo, *config, *args, "origin", branch], env)
        states.append(((result.returncode, result.stdout, result.stderr),
                       run([git, "-C", repo, "log", "-g", "--all", "--format=%gd %H %gs"], env).stdout,
                       run([git, "-C", repo, "for-each-ref"], env).stdout,
                       run([git, "-C", repo, "cat-file", "--batch-all-objects", "--batch-check"], env).stdout))
    expected, actual = states
    changed = [name for name, left, right in
               zip(("status/output", "reflogs", "refs", "objects"), expected, actual) if left != right]
    return not changed, (f"refetch mode={mode} different={changed!r} "
                         f"Git={expected[0]!r} ngit={actual[0]!r}"), "refetch-maintenance"


def filtered_fetch_case(root, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    url = "file://" + os.path.join(root, "repo.git")
    mode = rng.choice(["fetch", "dry-run", "missing-ref", "unsupported", "missing-repo",
                       "refmap", "existing", "no-op", "raw-url", "raw-path", "unknown-remote"])
    upstream = os.path.join(root, "repo.git")
    if mode not in ("unsupported",):
        run([git, "-C", upstream, "config", "uploadpack.allowFilter", "true"], env).check_returncode()
    args = ["fetch", "--filter=blob:none"]
    if mode == "dry-run":
        args.append("--dry-run")
    if mode == "refmap":
        args.append("--refmap=")
    args.append({"raw-url": url, "raw-path": upstream, "unknown-remote": "not-configured"}.get(mode, "origin"))
    if mode == "missing-ref":
        args.append("no-such-ref")
    states = []
    for executable, name in ((git, "ref-fetch"), (ngit, "ngit-fetch")):
        repo = os.path.join(root, name)
        address = os.path.join(root, "nonexistent") if mode == "missing-repo" else url
        run([git, "-C", repo, "remote", "add", "origin", address], env).check_returncode()
        if mode == "existing":
            run([git, "-C", repo, "fetch", "--quiet", "--filter=blob:limit=1", "origin"], env).check_returncode()
        if mode == "no-op":
            run([git, "-C", repo, "fetch", "--quiet", "origin"], env).check_returncode()
        result = run([executable, *args], env, cwd=repo)
        config = run([git, "-C", repo, "config", "--local", "--list"], env)
        inventory = run([git, "-C", repo, "cat-file", "--batch-all-objects", "--batch-check"], env)
        snapshot = directory_snapshot(repo)
        states.append((result.returncode, result.stdout, result.stderr,
                       config.stdout, inventory.stdout, snapshot))
    expected, actual = states
    return (expected == actual,
            f"filtered fetch case={mode} Git={expected[:3]!r} ngit={actual[:3]!r} "
            f"config_equal={expected[3] == actual[3]} objects_equal={expected[4] == actual[4]} "
            f"files_equal={expected[5] == actual[5]}", "fetch-filter-registration")


def remote_helper_preflight_case(root, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    helper = rng.choice(["ext", "fd"])
    destination = rng.choice(["false", "false unknown"]) if helper == "ext" else rng.choice(["3", "4,3", "bad"])
    command = rng.choice(["control", "push"])
    if command == "control":
        args = ["remote-" + helper, "origin", destination]
        data = rng.choice([b"", b"\n", b"capabilities\n", b"capabilities\n\n",
                           b"list\n", b"unknown command\n"])
    else:
        args = ["-c", f"protocol.{helper}.allow=" + rng.choice(["always", "never", "user"]),
                "push", helper + "::" + destination, rng.choice(["unknown-source", "+:::"])]
        env["GIT_PROTOCOL_FROM_USER"] = rng.choice(["0", "1"])
        data = None
    states = []
    for executable, name in ((git, "ref-fetch"), (ngit, "ngit-fetch")):
        repo = os.path.join(root, name)
        before = snapshot(repo)
        result = run([executable, *args], env, cwd=repo, stdin_data=data)
        states.append((result.returncode, result.stdout, result.stderr, before == snapshot(repo)))
    expected, actual = states
    return (expected == actual, f"{args!r} stdin={data!r} Git={expected!r} ngit={actual!r}",
            "remote-helper-preflight")


def send_pack_rpc_case(root, branch, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    work = os.path.join(root, "work")
    dry = rng.choice([True, False])
    stdin = rng.choice([True, False])
    status = rng.choice([True, False])
    branch_bytes = branch.encode()
    refspec = (f"{len(branch_bytes) + 5:04x}".encode() + branch_bytes + b"\n0000"
               if stdin else b"")
    options = ["--stateless-rpc"]
    if dry:
        options.append("--dry-run")
    if status:
        options.append("--helper-status")
    if stdin:
        options.append("--stdin")
    args = ["-C", work, "send-pack", *options, "peer.git", *([] if stdin else [branch])]

    def read_exact(stream, count):
        data = bytearray()
        while len(data) < count:
            if not select.select([stream], [], [], 5)[0]:
                raise TimeoutError("send-pack did not finish an RPC packet")
            part = stream.read(count - len(data))
            if not part:
                raise EOFError("incomplete send-pack RPC packet")
            data.extend(part)
        return bytes(data)

    def request_packets(stream):
        packets = []
        while (length := int(read_exact(stream, 4), 16)) != 0:
            packets.append(read_exact(stream, length - 4))
        return b"".join(packets)

    def commands(request):
        offset = 0
        result = []
        while (length := int(request[offset:offset + 4], 16)) != 0:
            end = offset + length
            result.append(re.sub(rb" agent=[^ ]+$", b" agent=CLIENT", request[offset + 4:end]))
            offset = end
        return result

    results = []
    for executable, name in ((git, "ref-remote.git"), (ngit, "ngit-remote.git")):
        peer = os.path.join(root, name)
        advertised = run([git, "receive-pack", "--stateless-rpc", "--advertise-refs", peer], env)
        advertised.check_returncode()
        data = refspec + advertised.stdout
        if dry:
            result = run([executable, *args], env, stdin_data=data)
            results.append((result.returncode, result.stdout, result.stderr, [], None))
        else:
            with subprocess.Popen([executable, *args], env=env, bufsize=0,
                                  stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                                  stderr=subprocess.PIPE) as sender:
                try:
                    sender.stdin.write(data)
                    request = request_packets(sender.stdout)
                    receiver = run([git, "receive-pack", "--stateless-rpc", peer],
                                   env, stdin_data=request)
                    out, err = sender.communicate(receiver.stdout, timeout=10)
                    results.append((sender.returncode, out, err, commands(request),
                                    (receiver.returncode, receiver.stdout, receiver.stderr)))
                finally:
                    if sender.poll() is None:
                        sender.kill()
                        sender.wait()
    peer_paths = [os.path.join(root, name) for name in ("ref-remote.git", "ngit-remote.git")]
    files_equal = directory_snapshot(peer_paths[0]) == directory_snapshot(peer_paths[1])
    inventories = [run([git, "-C", path, "cat-file", "--batch-all-objects", "--batch-check"],
                       env).stdout for path in peer_paths]
    return (results[0] == results[1] and files_equal and inventories[0] == inventories[1],
            f"send-pack RPC options={options!r} Git={results[0]!r} ngit={results[1]!r} "
            f"files_equal={files_equal} objects_equal={inventories[0] == inventories[1]}",
            "send-pack-rpc")


def send_pack_case(root, branch, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    mode = rng.choice(["matching-update", "already-current", "empty"])
    names = ("ref-remote.git", "ngit-remote.git")
    work = os.path.join(root, "work")
    if mode == "already-current":
        run([git, "-C", work, "reset", "--quiet", "--hard", "HEAD^"], env).check_returncode()
    elif mode == "empty":
        for name in names:
            run([git, "-C", os.path.join(root, name), "update-ref", "-d",
                 "refs/heads/" + branch], env).check_returncode()
    options = rng.choice([[], ["--dry-run"]])
    refs = rng.choice([[], [":"], ["+:"]])
    stdin_data = None
    if rng.randrange(2):
        options.append("--stdin")
        update = (branch + ":refs/heads/from-input").encode()
        stdin_data = rng.choice([
            b"", b":\n", b"\n", update, update + b"\r\n", update + b"\x00ignored\n",
            update + b"\n" + branch.encode() + b":refs/heads/second-input\n",
            update + b"\n\n", b"no-such-source\n",
        ])
        if rng.randrange(3) == 0:
            options.append(rng.choice(["--all", "--mirror"]))
    helper_status = rng.choice([[], ["--helper-status"],
                                ["--helper-status", "--no-helper-status"]])
    options += helper_status
    if helper_status == ["--helper-status"] and stdin_data is None and rng.randrange(3) == 0:
        refs = rng.choice([[":refs/heads/" + branch], [":refs/heads/missing"],
                           [branch + ":refs/heads/new"]])
    if rng.randrange(3) == 0:
        abbreviations = {"--dry-run": "--dry-r", "--stdin": "--stdi", "--helper-status": "--he",
                         "--no-helper-status": "--no-hel", "--all": "--al", "--mirror": "--mir"}
        options = [abbreviations.get(option, option) for option in options]
    if rng.randrange(8) == 0:
        options = [rng.choice(["--re", "--f", "--no-s", "--unknown", "-nvz", "--at=yes"])] + options
    if rng.randrange(3) == 0:
        options += rng.choice([["--signed"], ["--signed=if-asked"], ["--signed=on"],
                               ["--signed=no"], ["--signed", "--no-signed"], ["--signed=bogus"]])
    local = rng.randrange(3) == 0
    remote_mode = rng.choice([None, None, "configured", "split", "mismatched", "unknown",
                              "negated", "rewritten"])
    with socket.socket() as reserved:
        reserved.bind(("127.0.0.1", 0))
        port = reserved.getsockname()[1]
    argv = [git, "daemon", "--listen=127.0.0.1", f"--port={port}", "--export-all",
            "--base-path=" + root, "--disable=upload-pack", "--enable=receive-pack"]
    results = []
    caller_snapshots = []
    with subprocess.Popen(argv, env=env, stdout=subprocess.DEVNULL,
                          stderr=subprocess.DEVNULL) as daemon:
        try:
            if not listener_ready(port, daemon):
                raise TimeoutError("receive-only test daemon did not listen")
            for executable, name in zip((git, ngit), names):
                url = os.path.join(root, name) if local else f"git://127.0.0.1:{port}/{name}"
                caller = work
                remote_options = []
                if remote_mode:
                    caller = os.path.join(root, name + "-client")
                    shutil.copytree(work, caller)
                    setting = url
                    if remote_mode == "mismatched":
                        setting = os.path.join(root, "another-repository")
                    elif remote_mode == "rewritten":
                        setting = "wire-alias:" + name
                        replacement = root + "/" if local else f"git://127.0.0.1:{port}/"
                        run([git, "-C", caller, "config", f"url.{replacement}.insteadOf",
                             "wire-alias:"], env).check_returncode()
                    run([git, "-C", caller, "remote", "add", "advertised", setting], env).check_returncode()
                    run([git, "-C", caller, "remote", "set-url", "--add", "--push", "advertised",
                         os.path.join(root, "unused-push-address")], env).check_returncode()
                    remote_options = {
                        "unknown": ["--remote=unknown"],
                        "split": ["--remote", "advertised"],
                        "negated": ["--remote=unknown", "--no-remote"],
                    }.get(remote_mode, ["--remote=advertised"])
                result = run([executable, "-C", caller, "-c", "push.default=nothing",
                              "send-pack", *options, *remote_options, url, *refs],
                             env, stdin_data=stdin_data)
                results.append((result.returncode, result.stdout,
                                result.stderr.replace(name.encode(), b"remote.git")))
                if remote_mode:
                    snapshot = directory_snapshot(caller)
                    kind, config = snapshot[".git/config"]
                    snapshot[".git/config"] = kind, config.replace(name.encode(), b"remote.git")
                    caller_snapshots.append(snapshot)
        finally:
            if daemon.poll() is None:
                daemon.terminate()
                try:
                    daemon.wait(timeout=5)
                except subprocess.TimeoutExpired:
                    daemon.kill()
                    daemon.wait()
    repos = [os.path.join(root, name) for name in names]
    files_equal = directory_snapshot(repos[0]) == directory_snapshot(repos[1])
    if remote_mode:
        files_equal = files_equal and caller_snapshots[0] == caller_snapshots[1]
    object_lists = [run([git, "-C", path, "cat-file", "--batch-all-objects",
                         "--batch-check"], env).stdout for path in repos]
    objects_equal = object_lists[0] == object_lists[1]
    return (results[0] == results[1] and files_equal and objects_equal,
            f"send-pack options={options + refs!r} state={mode} local={local} "
            f"stdin={stdin_data!r} remote={remote_mode} Git={results[0]!r} "
            f"ngit={results[1]!r} files_equal={files_equal} objects_equal={objects_equal}",
            "send-pack")


def fetch_pack_diag_case(root, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    destinations = [
        "work", "./work", "../café repository.git", "/a/b:c", "",
        "file:///a%20b", "file://localhost/a", "file://host/%ZZ", "file:///~user",
        "git://127.0.0.1:9988/a", "git://[::1]:9988/~user/r", "git:///without-host",
        "git://127%2e0.0.1/a%2F%7E", "git://host/%00x", "git://host/%FF",
        "git://host/%20path?arg=1#ref", "git://host",
        "ssh://user@host:49/~user", "ssh://user@[::1]:22/r", "ssh://host:/x",
        "ssh://user@host:service/x", "ssh://host:65536/x", "ssh://u%40x@h:001/r",
        "[::1]:repo", "user@host:repo", "host:", "fd::3/a", "ext::printf test",
        "https://127.0.0.1/a", "custom+scheme://host/a", "SSH://host/a",
    ]
    url = rng.choice(destinations)
    args = ["fetch-pack", "--diag-url", url]
    results = []
    for executable, subdir in ((git, "ref-fetch"), (ngit, "ngit-fetch")):
        path = os.path.join(root, subdir)
        before = snapshot(path)
        result = run([executable, *args], env, cwd=path)
        results.append((result.returncode, result.stdout, result.stderr, before == snapshot(path)))
    expected, actual = results
    return (expected == actual, f"fetch-pack --diag-url {url!r} Git={expected!r} ngit={actual!r}",
            "fetch-pack-diag")


def fetch_pack_case(root, branch, tag, rng, ngit, git, home):
    env = dict(ENV, HOME=home)
    uploader = os.path.join(os.fsdecode(run([git, "--exec-path"], env).stdout).strip(),
                            "git-upload-pack")
    proxy = os.path.join(root, "upload")
    with open(proxy, "w", encoding="utf-8") as stream:
        stream.write('#!/bin/sh\ntee "$WIRE_REQUEST" | "$WIRE_UPLOADER" "$@"\n')
    os.chmod(proxy, 0o700)
    url = "file://" + os.path.join(root, "work")
    config = ["-c", "protocol.version=" + rng.choice(["0", "1", "2"])]
    options = rng.choice([["--keep"], ["-k"], ["-k", "--keep"], [], [], []])
    if not options:
        limit = rng.choice([None, "fetch.unpackLimit=0", "fetch.unpackLimit=1",
                            "fetch.unpackLimit=6", "fetch.unpackLimit=7",
                            "transfer.unpackLimit=6", "fetch.unpackLimit=100"])
        if limit is not None:
            config += ["-c", limit]
    options += ["--no-progress", "--upload-pack=" + proxy]
    options += rng.choice([[], ["--thin"], ["--no-thin"]])
    refs = rng.choice([["refs/heads/" + branch], ["refs/tags/" + tag], []])
    if rng.randrange(3) == 0:
        tip, parent = run([git, "-C", os.path.join(root, "work"), "rev-parse", "HEAD", "HEAD^"],
                          env).stdout.decode().split()
        refs = rng.choice([[tip], [tip.upper()], [parent], [tip, "refs/heads/" + branch, parent],
                           ["1" * len(tip)]])
        if parent in refs and rng.randrange(2):
            run([git, "-C", os.path.join(root, "work"), "config",
                 "uploadpack.allowReachableSHA1InWant", "true"], env).check_returncode()
    if not refs:
        options.append("--all")
    stdin_data = None
    if rng.randrange(2):
        options.append("--stdin")
        names = [("refs/heads/" + branch).encode(), ("refs/tags/" + tag).encode()]
        stdin_data = rng.choice([
            b"", b"\n", b"\n\r\n", b"\n".join(names), b"\n\n".join(names) + b"\n",
            b"\r\n".join(names) + b"\r\n", names[0] + b"\x00ignored\n",
            b"\n".join(names + [b"unknown", b"with\x1bcontrol"]) + b"\n",
        ])
    args = [*config, "fetch-pack", *options, url, *refs]

    def artifacts(directory):
        objects = os.path.join(directory, ".git", "objects")
        result = {}
        for folder, _, names in os.walk(objects):
            for name in names:
                path = os.path.join(folder, name)
                with open(path, "rb") as stream:
                    data = stream.read()
                if name.endswith(".keep"):
                    data = re.sub(rb"(?m)^fetch-pack [1-9][0-9]* on ", b"fetch-pack PID on ", data)
                result[os.path.relpath(path, objects)] = os.stat(path).st_mode & 0o777, data
        return result

    outcomes = []
    for executable, subdir in ((git, "ref-fetch"), (ngit, "ngit-fetch")):
        path = os.path.join(root, subdir)
        trace = os.path.join(root, subdir + "-request")
        result = run([executable, *args], dict(env, WIRE_UPLOADER=uploader, WIRE_REQUEST=trace),
                     cwd=path, stdin_data=stdin_data)
        thin_count = None
        if os.path.exists(trace):
            with open(trace, "rb") as stream:
                thin_count = len(re.findall(rb"(?<![A-Za-z])thin-pack(?![A-Za-z])", stream.read()))
        outcomes.append((result.returncode, result.stdout, result.stderr,
                         directory_snapshot(path), artifacts(path), thin_count))
    expected, actual = outcomes
    if expected == actual:
        return True, "", "fetch-pack"
    names = sorted(expected[4].keys() | actual[4].keys())
    differences = [name for name in names if expected[4].get(name) != actual[4].get(name)]
    return (False, f"fetch-pack options={config + options + refs!r} "
            f"Git={expected[:3]!r} ngit={actual[:3]!r} objects={differences!r} "
            f"repository_files_equal={expected[3] == actual[3]} "
            f"thin_requests={expected[5]}/{actual[5]} stdin={stdin_data!r}", "fetch-pack")


def one(seed, case, ngit, git, home, keep):
    if seed % 17 == 0:
        return remote_helper_case(seed, ngit, git, home)
    rng = random.Random(seed * 1000003 + case)
    root, cleanup, branch, tag = setup_case(git, home, rng, keep)
    preserve = False
    daemon = None
    try:
        if seed % 229 == 0:
            return shallow_clone_tags_case(root, branch, tag, rng, ngit, git, home)
        if seed % 223 == 0:
            return unsupported_filter_rounds_case(root, branch, rng, ngit, git, home)
        if seed % 211 == 0:
            return upload_v2_ready_case(root, branch, rng, ngit, git, home)
        if seed % 199 == 0:
            return remote_group_refetch_case(root, branch, rng, ngit, git, home)
        if seed % 197 == 0:
            return signed_send_pack_validation_case(root, rng, ngit, git, home)
        if seed % 193 == 0:
            return dry_fetch_order_case(root, rng, ngit, git, home)
        if seed % 191 == 0:
            return mapped_ipv6_transport_case(root, rng, ngit, git, home)
        if seed % 181 == 0:
            return skipping_negotiator_case(root, rng, ngit, git, home)
        if seed % 179 == 0:
            return noop_negotiator_case(root, branch, rng, ngit, git, home)
        if seed % 173 == 0:
            return upload_archive_case(root, branch, rng, ngit, git, home)
        if seed % 167 == 0:
            return empty_upload_advertisement_case(root, rng, ngit, git, home)
        if seed % 163 == 0:
            return legacy_upload_acks_case(root, branch, rng, ngit, git, home)
        if seed % 157 == 0:
            return ext_tag_backfill_case(root, branch, rng, ngit, git, home)
        if seed % 151 == 0:
            return fetch_prune_failure_case(root, rng, ngit, git, home)
        if seed % 149 == 0:
            return fetch_stdin_case(root, branch, rng, ngit, git, home)
        if seed % 139 == 0:
            return fetch_pack_unmatched_case(root, rng, ngit, git, home)
        if seed % 137 == 0:
            return fetch_storage_case(root, branch, rng, ngit, git, home)
        if seed % 131 == 0:
            return upload_pack_stateless_case(root, branch, rng, ngit, git, home)
        if seed % 127 == 0:
            return push_default_case(root, branch, rng, ngit, git, home)
        if seed % 109 == 0:
            return signed_push_case(root, branch, rng, ngit, git, home)
        if seed % 103 == 0:
            return push_negotiation_case(root, branch, rng, ngit, git, home)
        if seed % 97 == 0:
            return remote_fetch_jobs_case(root, rng, ngit, git, home)
        if seed % 89 == 0:
            return fetch_refmap_case(root, branch, rng, ngit, git, home)
        if seed % 83 == 0:
            return fetch_exclusion_case(root, branch, rng, ngit, git, home)
        if seed % 79 == 0:
            return max_push_input_case(root, branch, rng, ngit, git, home)
        if seed % 73 == 0:
            return shallow_push_case(root, branch, rng, ngit, git, home)
        if seed % 71 == 0:
            return empty_bundle_fetch_case(root, rng, ngit, git, home)
        if seed % 67 == 0:
            return prefetch_display_case(root, rng, ngit, git, home)
        if seed % 61 == 0:
            return fetch_pack_rpc_case(root, branch, rng, ngit, git, home)
        if seed % 59 == 0:
            return refetch_maintenance_case(root, branch, rng, ngit, git, home)
        if seed % 53 == 0:
            return fetch_pack_progress_case(root, branch, tag, rng, ngit, git, home)
        if seed % 47 == 0:
            return rejected_push_pack_case(root, branch, tag, rng, ngit, git, home)
        if seed % 41 == 0:
            return filtered_fetch_case(root, rng, ngit, git, home)
        if seed % 37 == 0:
            return remote_helper_preflight_case(root, rng, ngit, git, home)
        if seed % 31 == 0:
            return send_pack_rpc_case(root, branch, rng, ngit, git, home)
        if seed % 29 == 0:
            return send_pack_case(root, branch, rng, ngit, git, home)
        if seed % 23 == 0:
            return fetch_pack_diag_case(root, rng, ngit, git, home)
        if seed % 19 == 0:
            return fetch_pack_case(root, branch, tag, rng, ngit, git, home)
        command = rng.choice(["ls-remote", "clone", "fetch", "push"])
        push_default = None
        protocol_version = "0"
        port_sock = socket.socket()
        port_sock.bind(("127.0.0.1", 0))
        port = port_sock.getsockname()[1]
        port_sock.close()
        before = snapshot(root)
        server = os.path.join(os.path.dirname(__file__), "wire-daemon-once.py")
        ready = os.path.join(root, "server-ready")
        server_log_path = os.path.join(root, "server.log")
        server_log = open(server_log_path, "wb")
        export_all = rng.choice([True, False])
        strict = rng.choice([True, False])
        mode = rng.choice(["inetd", "listener"])
        if mode == "inetd":
            argv = [sys.executable, server, root, str(port), git, ready, ngit,
                    "1" if export_all else "0", "1" if strict else "0"]
        else:
            argv = [ngit, "daemon", "--reuseaddr", "--enable=receive-pack",
                    "--base-path=" + root, "--listen=127.0.0.1", "--port=" + str(port)]
            if export_all:
                argv.append("--export-all")
            if not strict and seed % 7 == 0:
                argv.append("--interpolated-path=" + root + "%D")
            if strict:
                argv.extend(["--strict-paths", os.path.join(root, "repo.git"),
                             os.path.join(root, "ref-remote.git"),
                             os.path.join(root, "ngit-remote.git")])
        daemon = subprocess.Popen(argv, env=dict(ENV, HOME=home, NGIT_CLIENT="0",
                                 NGIT_NO_IMAGE="1", NGIT_NO_ELC="1"),
                                  stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL,
                                  stderr=server_log)
        server_log.close()
        if mode == "inetd":
            ready_deadline = time.monotonic() + 15
            is_ready = False
            while time.monotonic() < ready_deadline:
                if os.path.exists(ready):
                    is_ready = daemon.poll() is None
                    break
                if daemon.poll() is not None:
                    break
                time.sleep(0.01)
        else:
            is_ready = listener_ready(port, daemon)
        for _attempt in range(3):
            if is_ready:
                break
            if daemon.poll() is None:
                daemon.terminate()
                daemon.wait(timeout=5)
            port_sock = socket.socket()
            port_sock.bind(("127.0.0.1", 0))
            port = port_sock.getsockname()[1]
            port_sock.close()
            if mode == "inetd":
                argv[3] = str(port)
            else:
                argv = ["--port=" + str(port) if item.startswith("--port=") else item
                        for item in argv]
            if os.path.exists(ready):
                os.unlink(ready)
            with open(server_log_path, "ab") as retry_log:
                daemon = subprocess.Popen(argv, env=dict(ENV, HOME=home, NGIT_CLIENT="0",
                                         NGIT_NO_IMAGE="1", NGIT_NO_ELC="1"),
                                          stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL,
                                          stderr=retry_log)
            if mode == "inetd":
                ready_deadline = time.monotonic() + 15
                is_ready = False
                while time.monotonic() < ready_deadline:
                    if os.path.exists(ready):
                        is_ready = daemon.poll() is None
                        break
                    if daemon.poll() is not None:
                        break
                    time.sleep(0.01)
            else:
                is_ready = listener_ready(port, daemon)
        if not is_ready:
            daemon.kill(); daemon.wait()
            preserve = keep
            detail = "server did not become ready"
            if preserve:
                detail += " folder=" + root
            return False, detail, "server"
        url = "git://127.0.0.1:%d/repo.git" % port
        protocol_version = rng.choice(["0", "2"])
        client_env = dict(ENV, HOME=home, GIT_TEST_PROTOCOL_VERSION=protocol_version)
        native_env = dict(client_env, NGIT_NO_IMAGE="1", NGIT_NO_ELC="1", NGIT_CLIENT="0")
        if command == "ls-remote":
            options = list(rng.choice(OPTIONS))
            ref = run([git, command, *options, url],
                      client_env)
            if mode == "inetd":
                open(ready + ".ngit", "w", encoding="ascii").close()
            ngit_run = run([ngit, command, *options, url], native_env)
            same_state = before == snapshot(root)
        elif command == "clone":
            options = list(rng.choice([[], ["-q"], ["--quiet"], ["--no-checkout"],
                                       ["--branch", branch], ["--branch", tag]]))
            if seed % 11 == 1:
                bundle = os.path.join(root, "bootstrap.bundle")
                run([git, "-C", os.path.join(root, "repo.git"), "bundle", "create",
                     bundle, "--all"], dict(ENV, HOME=home)).check_returncode()
                options.append("--bundle-uri=" + (bundle if seed % 2 else "file://" + bundle))
            ref_dir = os.path.join(root, "ref-run")
            ngit_dir = os.path.join(root, "ngit-run")
            os.mkdir(ref_dir); os.mkdir(ngit_dir)
            ref = run([git, command, *options, url, "clone"],
                      client_env, cwd=ref_dir)
            if mode == "inetd":
                open(ready + ".ngit", "w", encoding="ascii").close()
            ngit_run = run([ngit, command, *options, url, "clone"], native_env,
                           cwd=ngit_dir)
            ref_clone = os.path.join(ref_dir, "clone")
            ngit_clone = os.path.join(ngit_dir, "clone")
            ref_index = run([git, "-C", ref_clone,
                             "ls-files", "--stage", "-z"], dict(ENV, HOME=home))
            ngit_index = run([ngit, "-C", ngit_clone, "ls-files", "--stage", "-z"],
                             dict(ENV, HOME=home, NGIT_NO_IMAGE="1", NGIT_NO_ELC="1",
                                  NGIT_CLIENT="0"))
            same_state = (directory_snapshot(ref_clone) == directory_snapshot(ngit_clone)
                          and ref_index.returncode == ngit_index.returncode
                          and ref_index.stdout == ngit_index.stdout
                          and object_inventory(ngit, git, ref_clone, home)
                          and object_inventory(ngit, git, ngit_clone, home))
        elif command == "fetch":
            options = list(rng.choice([
                [], ["--quiet"], ["-q"], ["--no-tags"], ["--atomic"],
                ["--update-shallow"], ["--porcelain"], ["--set-upstream"],
                ["--prefetch"], ["--jobs=1"], ["--server-option=wire-test"],
                ["--refmap="], ["--refmap=+refs/heads/*:refs/remotes/test/*"],
                ["--prune"], ["--tags"], ["--no-write-fetch-head"],
                ["--recurse-submodules=no"], ["--depth=1"], ["--deepen=1"],
                ["--unshallow"],
                ["--shallow-since=2000-01-01"], ["--shallow-exclude=missing"],
                ["--multiple", "--jobs=2"],
                ["--stdin"],
                ["--negotiate-only", "--negotiation-tip=HEAD"],
                ["--negotiate-only"], ["--negotiation-tip=refs/heads/*"],
                ["--negotiation-tip=refs/no-matching-tip/*"],
                ["--prefetch", "--no-tags"], ["--refmap=", "--append"],
                ["--depth=3", "--tags"], ["--deepen=1", "--unshallow"]]))
            ref_dir = os.path.join(root, "ref-fetch")
            ngit_dir = os.path.join(root, "ngit-fetch")
            refspec = "+refs/heads/*:refs/remotes/origin/*"
            input_data = (refspec + "\n").encode() if "--stdin" in options else None
            cli_refspecs = [] if input_data is not None else [refspec]
            if "--prefetch" in options and rng.choice([True, False]):
                cli_refspecs = ["refs/tags/*:refs/tags/*"]
            config = rng.choice([[], ["-c", "fetch.prune=true"],
                                 ["-c", "fetch.pruneTags=true"],
                                 ["-c", "fetch.parallel=2"],
                                 ["-c", "fetch.showForcedUpdates=false"]])
            fetch_remote = url
            fetch_names = cli_refspecs
            fetch_mode = "remote"
            if "--multiple" in options:
                fetch_remote, fetch_names = "wire-first", ["wire-second"]
                fetch_mode = "multiple"
            elif rng.randrange(5) == 0:
                fetch_remote, fetch_names = "wire-group", []
                fetch_mode = "group"
            if fetch_mode != "remote":
                urls = [url, "git://127.0.0.1:%d/ref-remote.git" % port]
                for directory in (ref_dir, ngit_dir):
                    for name, remote_url in zip(("wire-first", "wire-second"), urls):
                        run([git, "-C", directory, "remote", "add", name, remote_url],
                            dict(ENV, HOME=home))
                    run([git, "-C", directory, "config", "remote.wire-second.tagOpt",
                         "--no-tags"], dict(ENV, HOME=home))
                    run([git, "-C", directory, "config", "--add",
                         "remotes.wire-group", "wire-first"], dict(ENV, HOME=home))
                    run([git, "-C", directory, "config", "--add",
                         "remotes.wire-group", "wire-second"], dict(ENV, HOME=home))
            ref = run([git, "-C", ref_dir, *config, command, *options,
                       fetch_remote, *fetch_names], client_env, stdin_data=input_data)
            if mode == "inetd":
                open(ready + ".ngit", "w", encoding="ascii").close()
            ngit_run = run([ngit, "-C", ngit_dir, *config, command, *options,
                            fetch_remote, *fetch_names], native_env, stdin_data=input_data)
            ref_index = run([git, "-C", ref_dir,
                             "ls-files", "--stage", "-z"], dict(ENV, HOME=home))
            ngit_index = run([ngit, "-C", ngit_dir, "ls-files", "--stage", "-z"],
                             dict(ENV, HOME=home, NGIT_NO_IMAGE="1", NGIT_NO_ELC="1",
                                  NGIT_CLIENT="0"))
            same_state = (directory_snapshot(ref_dir, fetch_mode != "remote") ==
                          directory_snapshot(ngit_dir, fetch_mode != "remote")
                          and ref_index.returncode == ngit_index.returncode
                          and ref_index.stdout == ngit_index.stdout
                          and object_inventory(ngit, git, ref_dir, home)
                          and object_inventory(ngit, git, ngit_dir, home))
        else:
            push_options = [[], ["--quiet"], ["-q"], ["--force"], ["--prune"],
                            ["--mirror"], ["--receive-pack=git-receive-pack"],
                            ["--force-with-lease"],
                            ["--force-with-lease=refs/heads/" + branch],
                            ["--force-with-lease", "refs/heads/" + branch],
                            ["--force-with-lease=refs/heads/" + branch + ":"],
                            ["--force-with-lease", "refs/heads/" + branch + ":"],
                            ["--force-with-lease=refs/heads/" + branch + ":" +
                             ("0" * 40)], ["--force-with-lease", "refs/heads/" + branch + ":" +
                             ("0" * 40)], ["--push-option", "wire-test"],
                            ["--receive-pack", "git-receive-pack"]]
            if mode == "inetd":
                push_options.extend([
                    ["--atomic"], ["--force-with-lease"],
                    ["--force-with-lease=refs/heads/" + branch + ":"],
                    ["--force-if-includes"], ["--follow-tags"],
                    ["--push-option=wire-test"]])
            options = list(rng.choice(push_options))
            ref_url = "git://127.0.0.1:%d/ref-remote.git" % port
            ngit_url = "git://127.0.0.1:%d/ngit-remote.git" % port
            work = os.path.join(root, "work")
            default_mode = rng.choice([None, "nothing", "matching", "current",
                                       "upstream", "simple"])
            push_default = default_mode
            ref_args = [git, "-C", work]
            ngit_args = [ngit, "-C", work]
            push_option_config = ["wire-one", "wire-two"] if mode == "inetd" else []
            push_force_if_includes = rng.choice(["true", "false"])
            ref_args.extend(["-c", "push.useForceIfIncludes=" + push_force_if_includes])
            ngit_args.extend(["-c", "push.useForceIfIncludes=" + push_force_if_includes])
            for value in push_option_config:
                ref_args.extend(["-c", "push.pushOption=" + value])
                ngit_args.extend(["-c", "push.pushOption=" + value])
            if default_mode:
                ref_args.extend(["-c", "push.default=" + default_mode])
                ngit_args.extend(["-c", "push.default=" + default_mode])
            ref_args.extend([command, *options, ref_url])
            ngit_args.extend([command, *options, ngit_url])
            if default_mode is None:
                ref_args.append("refs/heads/" + branch + ":refs/heads/" + branch)
                ngit_args.append("refs/heads/" + branch + ":refs/heads/" + branch)
            ref = run(ref_args,
                      client_env)
            if mode == "inetd":
                open(ready + ".ngit", "w", encoding="ascii").close()
            ngit_run = run(ngit_args, native_env)
            ref_dir = os.path.join(root, "ref-remote.git")
            ngit_dir = os.path.join(root, "ngit-remote.git")
            same_state = (directory_snapshot(ref_dir) == directory_snapshot(ngit_dir)
                          and object_inventory(ngit, git, ref_dir, home)
                          and object_inventory(ngit, git, ngit_dir, home))
        ref_error = git_stderr(ref)
        if command == "fetch" and fetch_mode != "remote":
            # Git can assign a shared auto-follow tag notice to either
            # parallel remote, depending on which worker wins the ref lock.
            ref_error = b"\n".join(
                line for line in ref_error.splitlines()
                if b"[new tag]" not in line and b"[tag update]" not in line)
            ngit_error = b"\n".join(
                line for line in ngit_run.stderr.splitlines()
                if b"[new tag]" not in line and b"[tag update]" not in line)
        else:
            ngit_error = ngit_run.stderr
        if command == "push":
            ref_error = ref_error.replace(b"ref-remote.git", b"ngit-remote.git")
        daemon.terminate()
        daemon.wait(timeout=5)
        after = snapshot(root)
        same = (ref.returncode == ngit_run.returncode and ref.stdout == ngit_run.stdout
                and ref_error == ngit_error and same_state and before == after)
        detail = ("command=%s options=%r default=%s protocol=%s git=(%d,%r,%r) ngit=(%d,%r,%r)" %
                  (command, options, push_default, protocol_version, ref.returncode, ref.stdout[:120], ref_error[:500],
                  ngit_run.returncode, ngit_run.stdout[:120], ngit_error[:500]))
        preserve = keep and not same
        if preserve:
            detail += " folder=" + root
        return same, detail, mode + "/" + command
    except Exception as error:
        if keep:
            preserve = True
            fields = locals()
            raise RuntimeError("mode=%s command=%s options=%r default=%s protocol=%s: %s folder=%s" %
                               (fields.get("mode"), fields.get("command"), fields.get("options"),
                                fields.get("push_default"), fields.get("protocol_version"), error, root)) from error
        raise
    finally:
        if daemon is not None and daemon.poll() is None:
            daemon.terminate()
            try:
                daemon.wait(timeout=3)
            except subprocess.TimeoutExpired:
                daemon.kill(); daemon.wait()
        if not preserve:
            cleanup()


def worker(worker_id, worker_count, ngit, git, initial, seconds, keep):
    home = tempfile.mkdtemp(prefix="wire-home-%d-" % worker_id)
    start = time.monotonic()
    cases = 0
    failures = 0
    counts = {}
    fixed_index = worker_id
    extra_index = 0
    template = os.path.join(home, "template")
    os.mkdir(template)
    ENV["GIT_TEMPLATE_DIR"] = template
    try:
        while time.monotonic() - start < seconds or fixed_index < len(initial):
            if fixed_index < len(initial):
                seed = initial[fixed_index]
                fixed_index += worker_count
            else:
                seed = (initial[(worker_id + extra_index) % len(initial)]
                        + (extra_index // len(initial) + 1) * 100000000
                        + worker_id * 1000003)
                extra_index += 1
            cases += 1
            try:
                same, detail, command = one(seed, cases, ngit, git, home, keep)
            except Exception as error:
                same, detail, command = False, str(error), "error"
            counts[command] = counts.get(command, 0) + 1
            if not same:
                failures += 1
                print("seed=%d case=%d %s" % (seed, cases, detail), flush=True)
                if not keep:
                    break
        return cases, failures, counts
    finally:
        shutil.rmtree(home, ignore_errors=True)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("ngit")
    parser.add_argument("--seeds", required=True)
    parser.add_argument("--seconds", type=int, required=True)
    parser.add_argument("--keep", action="store_true")
    parser.add_argument("--workers", type=int, default=min(4, os.cpu_count() or 1))
    args = parser.parse_args()
    git = shutil.which("git")
    ngit = os.path.abspath(args.ngit)
    if not git:
        parser.error("git was not found in PATH")
    if args.seconds < 1:
        parser.error("--seconds must be positive")
    initial = seeds(args.seeds)
    if args.workers < 1 or args.workers > 4:
        parser.error("--workers must be from 1 through 4")
    counts = {}
    cases = failures = 0
    with ProcessPoolExecutor(max_workers=args.workers) as pool:
        futures = [pool.submit(worker, i, args.workers, ngit, git, initial,
                               args.seconds, args.keep)
                   for i in range(args.workers)]
        for future in as_completed(futures):
            worker_cases, worker_failures, worker_counts = future.result()
            cases += worker_cases
            failures += worker_failures
            for name, count in worker_counts.items():
                counts[name] = counts.get(name, 0) + count
    print("wire-random: %d cases, %d differences; workers=%d; commands=%s" %
          (cases, failures, args.workers,
           ",".join("%s:%d" % pair for pair in sorted(counts.items()))))
    return 1 if not cases or failures else 0


if __name__ == "__main__":
    sys.exit(main())
