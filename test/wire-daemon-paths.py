#!/usr/bin/env python3
"""Compare Git daemon rejection of unsafe and malformed requests."""
import os
import signal
import socket
import shutil
import subprocess
import sys
import time

REAP = "/tmp/reap.py"
ENV = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           LC_ALL="C")


def packet(payload):
    return ("%04x" % (len(payload) + 4)).encode() + payload


def init_timeout_probe(executable, ngit, root, home):
    port_socket = socket.socket()
    port_socket.bind(("127.0.0.1", 0))
    port = port_socket.getsockname()[1]
    port_socket.close()
    command = [sys.executable, REAP, executable, "daemon", "--reuseaddr",
               "--listen=127.0.0.1", "--port=" + str(port), "--init-timeout=1",
               "--base-path=" + os.path.join(root, "base"), "--export-all"]
    env = dict(ENV, HOME=home)
    if ngit:
        env.update(NGIT_NO_IMAGE="1", NGIT_NO_ELC="1", NGIT_CLIENT="0")
    server = subprocess.Popen(command, env=env, stdin=subprocess.DEVNULL,
                              stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
                              start_new_session=True)
    client = None
    try:
        deadline = time.monotonic() + 5
        listening = False
        while time.monotonic() < deadline:
            if server.poll() is not None:
                return False
            probe = socket.socket()
            try:
                probe.bind(("127.0.0.1", port))
            except OSError:
                listening = True
                probe.close()
                break
            probe.close()
            time.sleep(0.02)
        if not listening:
            return False
        client = socket.create_connection(("127.0.0.1", port), timeout=2)
        client.settimeout(4)
        started = time.monotonic()
        data = client.recv(1)
        elapsed = time.monotonic() - started
        return data == b"" and 0.5 <= elapsed < 4
    except OSError:
        return False
    finally:
        if client is not None:
            client.close()
        try:
            os.killpg(server.pid, signal.SIGTERM)
        except ProcessLookupError:
            pass
        try:
            server.wait(timeout=3)
        except subprocess.TimeoutExpired:
            os.killpg(server.pid, signal.SIGKILL)
            server.wait()


def main():
    if len(sys.argv) != 2:
        print("usage: wire-daemon-paths.py NGIT", file=sys.stderr)
        return 2
    git = shutil.which("git")
    if not git:
        print("wire-daemon-paths: git not found", file=sys.stderr)
        return 2
    ngit = os.path.abspath(sys.argv[1])
    setup = r'''cd "$(mktemp -d)" || exit 1
gitcmd() { python3 "$REAP" "$WIRE_GIT" "$@"; }
mkdir base outside || exit 1
gitcmd init -q --bare base/repo.git || exit 1
gitcmd init -q --bare outside/repo.git || exit 1
touch base/repo.git/git-daemon-export-ok outside/repo.git/git-daemon-export-ok
ln -s "$PWD/outside/repo.git" base/link.git
printf '%s\n' "$PWD"
'''
    home = os.path.join(os.environ.get("TMPDIR", "/tmp"),
                        "ngit-daemon-path-home-%d" % os.getpid())
    os.makedirs(home, exist_ok=True)
    made = subprocess.run(["bash", "-c", setup], env=dict(ENV, HOME=home, REAP=REAP,
                                                          WIRE_GIT=git),
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=60)
    if made.returncode:
        print("wire-daemon-paths: setup failed: " + made.stderr.decode("utf-8", "replace"),
              file=sys.stderr)
        return 1
    root = made.stdout.decode().strip()
    cases = {
        "traversal": (packet(b"git-upload-pack /../outside/repo.git\0host=127.0.0.1\0"), False),
        "absolute": (packet(("git-upload-pack " + os.path.join(root, "outside/repo.git") +
                             "\0host=127.0.0.1\0").encode()), False),
        "symlink": (packet(b"git-upload-pack /link.git\0host=127.0.0.1\0"), False),
        "relative": (packet(b"git-upload-pack repo.git\0host=127.0.0.1\0"), False),
        "relative-relaxed": (packet(b"git-upload-pack repo.git\0"), True),
        "bad-hex": (b"zzzz", False),
        "oversized": (b"ffff", False),
        "truncated": (b"0010git", False),
    }
    failures = []
    for name, (message, relaxed) in cases.items():
        common = ["daemon", "--inetd"]
        if relaxed:
            common.append("--base-path-relaxed")
        common.extend(["--base-path=" + os.path.join(root, "base"),
                       "--export-all", "--timeout=0", "--init-timeout=0", "--max-connections=2"])
        if not relaxed:
            common.extend(["--strict-paths", os.path.join(root, "base/repo.git")])
        ref = subprocess.run([sys.executable, REAP, git, *common], env=dict(ENV, HOME=home),
                             input=message, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                             timeout=10)
        native = subprocess.run([ngit, *common], env=dict(ENV, HOME=home,
                                NGIT_NO_IMAGE="1", NGIT_NO_ELC="1", NGIT_CLIENT="0"),
                                input=message, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                                timeout=10)
        ref_err = ref.stderr.replace(b"reap.py: collected 0 orphans\n", b"")
        same = (ref.returncode == native.returncode and ref.stdout == native.stdout
                and ref_err == native.stderr)
        if not same:
            failures.append("%s git=(%d,%r,%r) ngit=(%d,%r,%r)" %
                            (name, ref.returncode, ref.stdout, ref_err,
                             native.returncode, native.stdout, native.stderr))
    if failures:
        shutil.rmtree(root, ignore_errors=True)
        shutil.rmtree(home, ignore_errors=True)
        print("\n".join(failures), file=sys.stderr)
        return 1
    if not (init_timeout_probe(git, False, root, home)
            and init_timeout_probe(ngit, True, root, home)):
        shutil.rmtree(root, ignore_errors=True)
        shutil.rmtree(home, ignore_errors=True)
        print("init-timeout probe failed", file=sys.stderr)
        return 1
    shutil.rmtree(root, ignore_errors=True)
    shutil.rmtree(home, ignore_errors=True)
    print("wire-daemon-paths: %d protocol cases and 2 timeout probes, 0 differences" % len(cases))
    return 0


if __name__ == "__main__":
    sys.exit(main())
