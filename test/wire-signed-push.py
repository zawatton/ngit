#!/usr/bin/env python3
"""Compare real OpenPGP pushes with Git clients and receivers over local transports."""
import os
from pathlib import Path
import re
from shlex import quote
import shutil
import signal
import socket
import subprocess
import sys
import time


def invoke(argv, env, cwd=None):
    return subprocess.run(argv, cwd=cwd, env=env, capture_output=True, timeout=20)


def git_ok(git, env, cwd, *args):
    result = invoke([git, *args], env, cwd)
    if result.returncode:
        raise RuntimeError((args, result.returncode, result.stderr))
    return result.stdout


def start_daemon(program, root, env):
    with socket.socket() as sock:
        sock.bind(("127.0.0.1", 0))
        port = sock.getsockname()[1]
    proc = subprocess.Popen([program, "daemon", "--listen=127.0.0.1", f"--port={port}",
                             "--base-path=" + str(root), "--export-all"],
                            cwd=root, env=env, stdin=subprocess.DEVNULL,
                            stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    try:
        for _ in range(120):
            try:
                with socket.create_connection(("127.0.0.1", port), timeout=0.1):
                    return proc, port
            except OSError:
                if proc.poll() is not None:
                    break
                time.sleep(0.02)
        raise RuntimeError("loopback daemon did not start")
    except BaseException:
        stop(proc)
        raise


def stop(proc):
    if proc.poll() is None:
        proc.terminate()
    try:
        proc.wait(timeout=5)
    except subprocess.TimeoutExpired:
        proc.kill()
        proc.wait()


def certificate_body(data):
    body = data.split(b"-----BEGIN PGP SIGNATURE-----", 1)[0]
    body = re.sub(rb"(?m)^(pusher .*>) [0-9]+ ([+-][0-9]{4})$", rb"\1 TIME \2", body)
    body = re.sub(rb"(?m)^nonce [0-9]+-[0-9a-f]+$", b"nonce NONCE", body)
    return body


def exercise(root, git, client, receiver, transport, command, env):
    target = root / "destination.git"
    git_ok(git, env, root, "init", "--bare", "--quiet", "--initial-branch=main", str(target))
    for key, value in (("receive.certNonceSeed", "wire-test-nonce"),
                       ("receive.advertisePushOptions", "true"),
                       ("daemon.receivepack", "true")):
        git_ok(git, env, target, "config", key, value)
    hook = target / "hooks" / "pre-receive"
    hook.parent.mkdir(exist_ok=True)
    hook.write_text("""#!/bin/sh
printf 'signature=%s nonce=%s options=%s,%s\n' \
       "$GIT_PUSH_CERT_STATUS" "$GIT_PUSH_CERT_NONCE_STATUS" \
       "$GIT_PUSH_OPTION_0" "$GIT_PUSH_OPTION_1" >&2
test "$GIT_PUSH_CERT_STATUS" = G && test "$GIT_PUSH_CERT_NONCE_STATUS" = OK || exit 1
printf '%s\n' "$GIT_PUSH_CERT" >"$WIRE_CERT_OID"
exec "$WIRE_GIT" cat-file blob "$GIT_PUSH_CERT" >"$WIRE_CERT_BODY"
""", encoding="utf-8")
    hook.chmod(0o755)
    oid_file = root / "certificate.oid"
    body_file = root / "certificate.body"
    launch_env = dict(env, WIRE_CERT_OID=str(oid_file), WIRE_CERT_BODY=str(body_file))
    daemon = port = None
    options = ["--signed", "--push-option=one", "--push-option=two"]
    try:
        if transport == "git":
            daemon, port = start_daemon(receiver, root, launch_env)
            url = f"git://127.0.0.1:{port}/destination.git"
        else:
            options.append("--receive-pack=" + quote(receiver) + " receive-pack")
            url = "../destination.git"
        result = invoke([client, command, *options, url, "HEAD:refs/heads/main"],
                        launch_env, root / "work")
        err = result.stderr.replace(f":{port}/".encode(), b":PORT/") if port else result.stderr
        oid = oid_file.read_bytes().strip() if oid_file.exists() else b""
        body = certificate_body(body_file.read_bytes()) if body_file.exists() else b""
        if port:
            body = body.replace(f"pushee git://127.0.0.1:{port}/".encode(),
                                b"pushee git://127.0.0.1:PORT/")
        refs = git_ok(git, env, target, "for-each-ref")
        objects = git_ok(git, env, target, "cat-file", "--batch-all-objects", "--batch-check")
        return (result.returncode, result.stdout, err, refs, body,
                tuple(line for line in objects.splitlines() if line.split()[0] != oid))
    finally:
        if daemon:
            stop(daemon)
        for path in (oid_file, body_file):
            if path.exists():
                path.unlink()
        shutil.rmtree(target)


def main():
    git = shutil.which("git")
    if len(sys.argv) != 2 or not git:
        raise SystemExit("usage: wire-signed-push.py NGIT (with git and gpg on PATH)")
    new_dir = subprocess.check_output(["sh", "-c", 'cd "$(mktemp -d)" || exit 1\npwd'], text=True)
    root = Path(new_dir.rstrip("\n"))
    env = {key: value for key, value in os.environ.items() if not key.startswith("GIT_")}
    ngit = os.path.abspath(sys.argv[1])
    try:
        for name in ("template", "home", "gpg"):
            (root / name).mkdir(mode=0o700)
        env.update(HOME=str(root / "home"), GNUPGHOME=str(root / "gpg"), TZ="UTC", LC_ALL="C",
                   GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
                   GIT_TEMPLATE_DIR=str(root / "template"), WIRE_GIT=git,
                   GIT_AUTHOR_NAME="Wire Test", GIT_COMMITTER_NAME="Wire Test",
                   GIT_AUTHOR_EMAIL="wire@example.invalid", GIT_COMMITTER_EMAIL="wire@example.invalid",
                   GIT_AUTHOR_DATE="1700000000 +0000", GIT_COMMITTER_DATE="1700000000 +0000")
        key = invoke(["gpg", "--batch", "--pinentry-mode", "loopback", "--passphrase", "",
                      "--quick-generate-key", "Wire Test <wire@example.invalid>", "ed25519", "sign", "0"], env)
        key.check_returncode()
        git_ok(git, env, root, "init", "--quiet", "--initial-branch=main", "work")
        git_ok(git, env, root / "work", "commit", "--quiet", "--allow-empty", "-m", "initial")
        failures = count = 0
        for transport in ("file", "git"):
            for command in ("push", "send-pack"):
                expected = exercise(root, git, git, git, transport, command, env)
                for client, receiver in ((ngit, git), (git, ngit), (ngit, ngit)):
                    actual = exercise(root, git, client, receiver, transport, command, env)
                    count += 1
                    if expected[0] or expected != actual:
                        failures += 1
                        differing = [part for part, a, b in zip(
                            ("status", "stdout", "stderr", "refs", "certificate", "objects"),
                            expected, actual) if a != b]
                        print(transport, command, client == ngit, receiver == ngit, differing, actual[:3])
        print(f"wire signed push: {count} comparisons, {failures} differences")
        return bool(failures)
    finally:
        if (root / "gpg").is_dir():
            agent = invoke(["gpg-connect-agent", "--no-autostart", "GETINFO pid", "/bye"], env)
            found = re.search(rb"(?m)^D ([0-9]+)$", agent.stdout)
            if found:
                try:
                    os.kill(int(found.group(1)), signal.SIGTERM)
                except ProcessLookupError:
                    pass
        shutil.rmtree(root)


if __name__ == "__main__":
    raise SystemExit(main())
