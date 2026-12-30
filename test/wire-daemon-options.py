#!/usr/bin/env python3
"""Compare daemon options with Git on loopback. Usage: wire-daemon-options.py NGIT [SEED [COUNT]]."""

import argparse
import atexit
import os
from pathlib import Path
import pwd
import random
import re
import select
import shutil
import socket
import subprocess
import time


def run(argv, env, data=None):
    return subprocess.run(argv, env=env, input=data, capture_output=True, timeout=10)


def result(command, env, data):
    value = run(command, env, data)
    return value.returncode, value.stdout, value.stderr


def idle_result(client, version, directory):
    if version is not None:
        packet = f"git-upload-pack /{directory}\0host=127.0.0.1\0\0version={version}\0".encode()
        client.sendall(b"%04x" % (len(packet) + 4) + packet)
        client.settimeout(5)
        advertisement = bytearray()
        while not advertisement.endswith(b"0000"):
            chunk = client.recv(4096)
            if not chunk:
                raise RuntimeError("daemon closed before its advertisement")
            advertisement.extend(chunk)
    client.settimeout(2)
    try:
        return 0, client.recv(1024), b""
    except TimeoutError:
        return 0, b"connection still open", b""


def query(exe, git, env, port, options, directory, client=("ls-remote",), trailing=(),
          idle=False, version=None, hold=False, host=None):
    command = [exe, "daemon", "--listen=127.0.0.1", f"--port={port}",
               "--reuseaddr", *options]
    with subprocess.Popen(command, env=env, stdin=subprocess.DEVNULL,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE) as server:
        try:
            for _ in range(250):
                if server.poll() is not None:
                    stdout, stderr = server.communicate()
                    return server.returncode, stdout, stderr
                try:
                    peer = socket.create_connection(("127.0.0.1", port), timeout=0.2)
                    break
                except OSError:
                    time.sleep(0.02)
            else:
                raise TimeoutError("daemon did not listen")
            with peer:
                if idle:
                    return idle_result(peer, version, directory)
                if not hold:
                    peer.close()
                client_env = env if host is None else dict(env, GIT_OVERRIDE_VIRTUAL_HOST=host)
                response = result([git, *client, f"git://127.0.0.1:{port}/{directory}", *trailing],
                                  client_env, b"")
            return tuple(part.replace(str(port).encode(), b"PORT") if isinstance(part, bytes)
                         else part for part in response)
        finally:
            if server.poll() is None:
                server.terminate()
                try:
                    server.wait(timeout=5)
                except subprocess.TimeoutExpired:
                    server.kill()
                    server.wait()


def inetd_query(exe, git, env, options, directory, path_prefix="/"):
    command = [exe, "daemon", "--inetd", *options]
    template = " ".join(arg.replace("%", "%%").replace(" ", "% ") for arg in command)
    return result([git, "-c", "protocol.ext.allow=always", "ls-remote",
                   f"ext::{template} %G{path_prefix}{directory}"], env, b"")


def log_stderr(value):
    return re.sub(rb"\[\d+\]", b"[PID]", value)


def verbose_result(exe, git, env, directory, malformed=False):
    with socket.socket() as reserved:
        reserved.bind(("127.0.0.1", 0))
        port = reserved.getsockname()[1]
    args = [exe, "daemon", "--listen=127.0.0.1", f"--port={port}",
            "--base-path=base", "--export-all", "--verbose"]
    with subprocess.Popen(args, env=env, stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, bufsize=0) as daemon:
        log = b""
        try:
            if not select.select([daemon.stderr], [], [], 5)[0]:
                raise TimeoutError("daemon did not report readiness")
            log = daemon.stderr.readline()
            if malformed:
                with socket.create_connection(("127.0.0.1", port), timeout=3) as client:
                    client.sendall(b"NOPE")
                    response = client.recv(1)
            else:
                response = result([git, "ls-remote", f"git://127.0.0.1:{port}/{directory}"],
                                  env, b"")
            while b"Disconnected" not in log:
                if not select.select([daemon.stderr], [], [], 4)[0]:
                    raise TimeoutError("daemon did not report disconnection")
                line = daemon.stderr.readline()
                if not line:
                    break
                log += line
        finally:
            if daemon.poll() is None:
                daemon.terminate()
            stdout, stderr = daemon.communicate(timeout=5)
    log = re.sub(rb"127\.0\.0\.1:\d+", b"127.0.0.1:PORT", log_stderr(log + stderr))
    if not malformed:
        code, out, err = response
        response = code, out, err.replace(str(port).encode(), b"PORT")
    return daemon.returncode, stdout, log, response


def pid_file_result(exe, env, form):
    pid_path, target = Path("daemon.pid"), Path("pid-target")
    pid_path.unlink(missing_ok=True)
    target.unlink(missing_ok=True)
    if form == "symlink":
        pid_path.symlink_to(target)
    if form == "existing":
        pid_path.write_bytes(b"existing")
    options = {
        "new": ["--pid-file=daemon.pid"],
        "existing": ["--pid-file=daemon.pid"],
        "symlink": ["--pid-file=daemon.pid"],
        "split": ["--pid-file", "daemon.pid"],
        "missing-parent": ["--pid-file=missing/daemon.pid"],
        "empty": ["--pid-file="],
        "directory": ["--pid-file=base"],
    }[form]
    with socket.socket() as reserved:
        reserved.bind(("127.0.0.1", 0))
        port = reserved.getsockname()[1]
    argv = [exe, "daemon", "--listen=127.0.0.1", f"--port={port}", *options]
    with subprocess.Popen(argv, stdout=subprocess.PIPE, stderr=subprocess.PIPE, env=env) as daemon:
        pid_bytes = None
        try:
            if form in ("new", "existing", "symlink"):
                for _ in range(250):
                    if pid_path.exists():
                        data = pid_path.read_bytes()
                        if re.fullmatch(rb"[1-9][0-9]*\n", data):
                            try:
                                os.kill(int(data), 0)
                            except ProcessLookupError:
                                pass
                            else:
                                pid_bytes = data
                                break
                    if daemon.poll() is not None:
                        break
                    time.sleep(0.02)
                if daemon.poll() is None:
                    daemon.terminate()
            stdout, stderr = daemon.communicate(timeout=5)
        finally:
            if daemon.poll() is None:
                daemon.kill()

    def snapshot(path):
        data = path.read_bytes() if path.exists() else None
        return path.is_symlink(), b"PID\n" if pid_bytes is not None and data == pid_bytes else data

    return daemon.returncode, stdout, stderr, snapshot(pid_path), snapshot(target)


def fixture(git, env):
    commands = [
        ["init", "-q", "-b", "main", "source"],
        ["-C", "source", "add", "first"],
        ["-C", "source", "commit", "-qm", "first"],
        ["-C", "source", "add", "second"],
        ["-C", "source", "commit", "-qm", "second"],
        ["clone", "-q", "--bare", "source", "base/repo.git"],
        ["-C", "base/repo.git", "tag", "release"],
    ]
    Path("source").mkdir()
    Path("source/first").write_text("one\n", encoding="utf-8")
    Path("source/second").write_text("two\n", encoding="utf-8")
    for command in commands:
        run([git, *command], env, b"").check_returncode()
    for value in ("localhost", "127.0.0.1", "0.0.0.0", "4711", "other", "%"):
        shutil.copytree("base/repo.git", Path("base") / value / "repo.git")
    Path("base/link.git").symlink_to("repo.git")
    Path("linked-base").symlink_to("base")
    shutil.copytree("base/repo.git", "base/café.git")
    shutil.copytree("base/repo.git", "base/directory name.git")
    shutil.copytree("source", "base/worktree-root-marker")
    Path("base/worktree-root-marker/git-daemon-export-ok").touch()
    shutil.copytree("source", "base/worktree-git-marker")
    Path("base/worktree-git-marker/.git/git-daemon-export-ok").touch()
    shutil.copytree("base/repo.git", "base/marked.git")
    Path("base/marked.git/git-daemon-export-ok").touch()
    for name, key, value in (("upload-off", "uploadpack", "false"),
                             ("upload-on", "uploadpack", "true"),
                             ("receive-off", "receivepack", "false"),
                             ("receive-on", "receivepack", "true")):
        repo = Path("base") / (name + ".git")
        shutil.copytree("base/repo.git", repo)
        run([git, "-C", str(repo), "config", "daemon." + key, value], env, b"").check_returncode()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("ngit")
    parser.add_argument("seed", type=int, nargs="?", default=1000)
    parser.add_argument("count", type=int, nargs="?", default=16)
    args = parser.parse_args()
    git = shutil.which("git")
    ngit = os.path.abspath(args.ngit)
    scratch = run(["sh", "-c", 'cd "$(mktemp -d)" || exit 1\npwd'], os.environ, b"")
    scratch.check_returncode()
    root = os.fsdecode(scratch.stdout.rstrip(b"\n"))
    atexit.register(shutil.rmtree, root, ignore_errors=True)
    os.chdir(root)
    env = dict(os.environ, HOME=str(Path("home").resolve()), LC_ALL="C",
               GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
               GIT_AUTHOR_NAME="Wire", GIT_AUTHOR_EMAIL="wire@example.invalid",
               GIT_COMMITTER_NAME="Wire", GIT_COMMITTER_EMAIL="wire@example.invalid")
    env.setdefault("NGIT_NO_IMAGE", "1")
    Path("home").mkdir()
    fixture(git, env)
    base = str(Path("base").resolve())
    fallback = base.lstrip("/") + "/repo.git"
    (Path("base") / fallback).mkdir(parents=True)
    syntax = [
        ("base-missing", ["--base-path=missing"]),
        ("base-empty", ["--base-path="]),
        ("base-argument-omitted", ["--base-path"]),
        ("base-split", ["--base-path", "base"]),
        ("base-prefix", ["--base-p=base"]),
        ("enable-short-name", ["--enable=receivepack"]),
        ("enable-prefixed-name", ["--enable=git-upload-pack"]),
        ("disable-short-name", ["--disable=uploadpack"]),
        ("enable-empty", ["--enable="]),
        ("enable-split", ["--enable", "receive-pack"]),
        ("override-short-name", ["--allow-override=receivepack"]),
        ("override-prefixed-name", ["--forbid-override=git-upload-archive"]),
        ("listen-omitted", ["--listen"]),
        ("listen-split", ["--listen", "127.0.0.1"]),
        ("listen-empty", ["--listen="]),
        ("port-omitted", ["--port"]),
        ("port-split", ["--port", "1"]),
        ("port-empty", ["--port="]),
        ("port-suffix", ["--port=123x"]),
        ("port-leading-sign", ["--port=+123"]),
        ("timeout-split", ["--timeout", "1"]),
        ("timeout-atoi", ["--timeout=unused"]),
        ("init-timeout-split", ["--init-timeout", "1"]),
        ("init-timeout-signed", ["--init-timeout=-1"]),
        ("max-connections-split", ["--max-connections", "1"]),
        ("max-connections-atoi", ["--max-connections=unused"]),
        ("inetd-strict-no-directories", ["--strict-paths"]),
        ("inetd-strict-stderr", ["--strict-paths", "--log-destination=stderr"]),
        ("inetd-strict-silent", ["--strict-paths", "--log-destination=none"]),
    ]
    hand = [
        ("base-relative", ["--base-path=base"], "repo.git"),
        ("base-absolute", ["--base-path=" + base], "repo.git"),
        ("base-overridden", ["--base-path=missing", "--base-path=base"], "repo.git"),
        ("base-suffix", ["--base-path=base"], "repo"),
        ("base-missing-repository", ["--base-path=base"], "missing.git"),
        ("base-utf8", ["--base-path=base"], "caf%C3%A9.git"),
        ("base-space", ["--base-path=base"], "directory%20name.git"),
        ("base-terminated", ["--base-path=" + base, "--", base], "repo.git"),
        ("base-no-fallback", ["--base-path=base"], fallback),
        ("base-relaxed-shadowed", ["--base-path=base", "--base-path-relaxed"], fallback),
        ("base-relaxed-missing-mapping", ["--base-path=base", "--base-path-relaxed"],
         base.lstrip("/") + "/directory%20name.git"),
    ]

    strict_paths = [
        ("repo.git", base + "/repo.git"),
        ("repo.git", base),
        ("repo.git", "base/repo.git"),
        ("repo", base + "/repo"),
        ("worktree-git-marker", base + "/worktree-git-marker"),
        ("worktree-git-marker/.git", base + "/worktree-git-marker/.git"),
        ("worktree-git-marker/.git/", base + "/worktree-git-marker/.git/"),
    ]

    service_options = [
        ("upload enabled", ["--enable=upload-pack"], "repo.git", False),
        ("upload disabled", ["--disable=upload-pack"], "repo.git", False),
        ("upload default off in repo", [], "upload-off.git", False),
        ("repo overrides enable", ["--enable=upload-pack"], "upload-off.git", False),
        ("repo overrides disable", ["--disable=upload-pack"], "upload-on.git", False),
        ("forbid override", ["--disable=upload-pack", "--forbid-override=upload-pack"], "upload-on.git", False),
        ("allow override again", ["--disable=upload-pack", "--forbid-override=upload-pack",
                                  "--allow-override=upload-pack"], "upload-on.git", False),
        ("receive default", [], "repo.git", True),
        ("receive enabled", ["--enable=receive-pack"], "repo.git", True),
        ("receive disabled", ["--enable=receive-pack", "--disable=receive-pack"], "repo.git", True),
        ("receive config true", [], "receive-on.git", True),
        ("receive config false", ["--enable=receive-pack"], "receive-off.git", True),
        ("receive forbid override", ["--forbid-override=receive-pack"], "receive-on.git", True),
        ("receive allow override again", ["--forbid-override=receive-pack",
                                          "--allow-override=receive-pack"], "receive-on.git", True),
    ]

    failures = 0

    def compare(name, values):
        nonlocal failures
        expected, actual = values
        if expected != actual:
            failures += 1
            print(f"{name} Git={expected!r} ngit={actual!r}")

    for name, options in syntax:
        compare(name, [result([exe, "daemon", "--inetd", *options], env, b"")
                       for exe in (git, ngit)])

    def compare_query(name, options, directory, export_all=True, receive=False,
                      idle=False, version=None, hold=False, host=None):
        with socket.socket() as reservation:
            reservation.bind(("127.0.0.1", 0))
            port = reservation.getsockname()[1]
        # Keep -- before the directory list when exercising the end of options.
        options = (["--export-all"] if export_all else []) + options
        client = ("-C", "source", "push", "--dry-run") if receive else ("ls-remote",)
        trailing = ("main",) if receive else ()
        compare(name, [query(exe, git, env, port, options, directory, client, trailing, idle, version, hold, host)
                       for exe in (git, ngit)])

    for name, options, directory in hand:
        compare_query(name, options, directory)
    for directory, folder in strict_paths:
        compare_query(f"strict {directory} with {folder}", ["--base-path=" + base,
                      "--strict-paths", folder], directory)
    exports = ("repo.git", "marked.git", "worktree-root-marker", "worktree-git-marker")
    for directory in exports:
        for export_all in (False, True):
            compare_query(f"export-all={export_all} {directory}", ["--base-path=base"],
                          directory, export_all)

    for name, options, directory, receive in service_options:
        compare_query(name, ["--base-path=base", *options], directory, receive=receive)

    timeouts = [
        ("initial inherited", ["--timeout=1"], None),
        ("initial explicit", ["--init-timeout=1"], None),
        ("initial zero inherits", ["--timeout=1", "--init-timeout=0"], None),
        ("v0 cleared", ["--init-timeout=1", "--timeout=0"], 0),
        ("v0 active", ["--init-timeout=1", "--timeout=1"], 0),
        ("v2 idle", ["--init-timeout=1", "--timeout=1"], 2),
    ]
    for name, flags, version in timeouts:
        compare_query(name, ["--base-path=base", *flags], "repo.git",
                      idle=True, version=version)

    limits = [1, 2, 0, -1]
    for limit in limits:
        compare_query(f"max-connections={limit}", ["--base-path=base",
                      f"--max-connections={limit}"], "repo.git", hold=True)

    inetd_cases = [
        (["--base-path=base", "--export-all"], "repo.git"),
        (["--base-path=base", "--export-all", "--reuseaddr"], "repo.git"),
        (["--base-path=base", "--export-all", "--pid-file=unused.pid"], "repo.git"),
        (["--base-path=base"], "marked.git"),
        (["--base-path=" + base, "--strict-paths", "--export-all", base + "/repo.git"], "repo.git"),
    ]
    for index, (flags, directory) in enumerate(inetd_cases, 1):
        compare(f"inetd case={index}", [inetd_query(exe, git, env, flags, directory)
                                       for exe in (git, ngit)])

    def compare_occupied(name, reuse, destination):
        options = ["--reuseaddr"] if reuse else []
        with socket.socket() as occupied:
            occupied.bind(("127.0.0.1", 0))
            occupied.listen()
            port = occupied.getsockname()[1]
            values = []
            for exe in (git, ngit):
                status, stdout, stderr = result(
                    [exe, "daemon", "--listen=127.0.0.1", f"--port={port}",
                     f"--log-destination={destination}", *options], env, b"")
                values.append((status, stdout, re.sub(rb"(?m)^\[\d+\]", b"[PID]", stderr)))
        compare(name, values)

    destinations = ("stderr", "syslog", "none")
    for destination in destinations:
        for reuse in (False, True):
            compare_occupied(f"occupied-{destination}-reuse={reuse}", reuse, destination)

    pid_forms = ("new", "existing", "symlink", "split", "missing-parent", "empty", "directory")
    for form in pid_forms:
        compare(f"pid-file-{form}", [pid_file_result(exe, env, form) for exe in (git, ngit)])

    packets = [
        b"", b"f", b"NOPE", b"0000", b"0001", b"0002", b"0003", b"0004",
        b"ffff", b"000bhi", b"0006hi", b"000cgit-foo\0",
    ]
    for body in (b"git-upload-pack /repo.git\0bad=x\0",
                 b"git-upload-pack /repo.git\0host=localhost\0bad=x\0"):
        packets.append(f"{len(body) + 4:04x}".encode() + body)

    def compare_packet(name, data, destination):
        options = ["--verbose", f"--log-destination={destination}"]
        values = []
        for exe in (git, ngit):
            code, stdout, stderr = result([exe, "daemon", "--inetd", *options], env, data)
            values.append((code, stdout, log_stderr(stderr)))
        compare(name, values)

    for destination in destinations:
        for i, data in enumerate(packets):
            compare_packet(f"packet-{i}-{destination}", data, destination)

    verbose_cases = (("repo.git", False), ("nothing", False), ("", True))
    for directory, malformed in verbose_cases:
        compare(f"verbose-{directory}-malformed={malformed}",
                [verbose_result(exe, git, env, directory, malformed) for exe in (git, ngit)])

    interpolation = (
        ("%D", None), ("base/%H%D", "LOCALHOST:4711"),
        ("base/%H%D", "localhost."), ("base/%H%D", "../localhost"),
        ("base/%H%D", "/localhost"), ("base/%H%D", ""),
        ("base/%P%D", "localhost:4711"), ("base/%P%D", "localhost:other"),
        ("base/%CH%D", "LOCALHOST"), ("base/%IP%D", "localhost"),
        ("base/%IP%D", "127.0.0.1"), ("base/%%%D", "localhost"),
        ("base/%X%D", "localhost"), ("base/other%D", "localhost"),
        (base + "/%H%D", "localhost"), ("base/%IP%D", "[::1]"),
        ("base/%H%D", " localhost"), ("base/%P%D", "localhost:/other..."),
    )

    def compare_interpolation(name, pattern, host, directory):
        options = ["--export-all", "--base-path=base", "--interpolated-path=" + pattern]
        if host is None:
            compare(name, [inetd_query(exe, git, env, options, directory) for exe in (git, ngit)])
        else:
            compare_query(name, options[1:], directory, host=host)

    for pattern, host in interpolation:
        compare_interpolation(f"interpolated-{pattern}-host={host!r}", pattern, host, "repo.git")

    account = pwd.getpwuid(os.getuid())
    user_area = os.path.relpath(base, account.pw_dir)
    user_path = "--user-path=" + user_area
    user = "~" + account.pw_name
    user_cases = (
        ("enabled", [user_path], user + "/repo.git"),
        ("enabled-no-dotgit", [user_path], user + "/repo"),
        ("enabled-utf8", [user_path], user + "/café.git"),
        ("disabled", [], user + "/repo.git"),
        ("empty", ["--user-path="], user + "/" + Path(root).name + ".git"),
        ("bare-flag", ["--user-path"], user + "/" + Path(root).name + ".git"),
        ("absolute-request", [user_path], "/" + user + "/repo.git"),
        ("absolute-option", ["--user-path=" + base], user + "/repo.git"),
        ("unknown-user", [user_path], "~missing-wire-test-account/repo.git"),
        ("missing-user", [user_path], "~/repo.git"),
        ("parent", [user_path], user + "/../repo.git"),
        ("double-slash", [user_path], user + "//repo.git"),
        ("dot", [user_path], user + "/./repo.git"),
        ("base-request", [user_path, "--base-path=base"], "/repo.git"),
    )

    def compare_user_path(name, options, path):
        compare(name, [inetd_query(exe, git, env, ["--export-all", *options], path, "")
                       for exe in (git, ngit)])

    for label, options, path in user_cases:
        compare_user_path("user-path-" + label, options, path)

    whitelist = (
        ("base", "repo.git", "base"), ("base", "repo.git", "./base"),
        ("./base", "repo.git", "base"), ("base", "repo.git", base),
        (base, "repo.git", "base"), ("base", "repo.git", "base/"),
        ("base/", "repo.git", "base/"), ("base", "repo.git", "base/repo.git/"),
        ("base", "repo", "base/repo"), ("base", "repo", "base/repo.git"),
        ("base", "worktree-git-marker", "base/worktree-git-marker"),
        ("base", "worktree-git-marker", "base/worktree-git-marker/.git"),
        ("base", "worktree-git-marker/.git", "base/worktree-git-marker"),
        ("base", "link.git", "base/link.git"), ("base", "link.git", "base/repo.git"),
        ("base", "repo.git", "base/link.git"),
        ("linked-base", "repo.git", "base"), ("linked-base", "repo.git", "linked-base"),
        ("base", "repo.git", "bas"), ("base", "repo.git", "base/repo"),
    )

    def compare_whitelist(name, base_option, directory, folder):
        compare_query(name, ["--base-path=" + base_option, "--", folder], directory)

    for base_option, directory, folder in whitelist:
        compare_whitelist(f"whitelist-{base_option}-{directory}-{folder}", base_option,
                          directory, folder)

    for seed in range(args.seed, args.seed + args.count):
        rng = random.Random(seed)
        options = ["--base-path=" + rng.choice(["base", "./base", base, base + "/"])]
        if rng.choice([False, True]):
            options.insert(0, "--base-path=unused")
        scenario = rng.randrange(14)
        if scenario == 13:
            base_option, directory, folder = rng.choice(whitelist)
            compare_whitelist(f"seed={seed} case=whitelist-{base_option}-{directory}-{folder}",
                              base_option, directory, folder)
            continue
        if scenario == 12:
            label, flags, path = rng.choice(user_cases)
            compare_user_path(f"seed={seed} case=user-path-{label}", flags, path)
            continue
        if scenario == 11:
            pattern, host = rng.choice(interpolation)
            directory = rng.choice(["repo.git", "repo", "missing.git"])
            compare_interpolation(f"seed={seed} case=interpolated-{pattern}-{directory}-host={host!r}",
                                  pattern, host, directory)
            continue
        if scenario == 10:
            directory, malformed = rng.choice(verbose_cases)
            compare(f"seed={seed} case=verbose-{directory}-malformed={malformed}",
                    [verbose_result(exe, git, env, directory, malformed) for exe in (git, ngit)])
            continue
        if scenario == 9:
            compare_packet(f"seed={seed} case=daemon-packet",
                           rng.choice(packets), rng.choice(destinations))
            continue
        if scenario == 8:
            form = rng.choice(pid_forms)
            compare(f"seed={seed} case=pid-file-{form}",
                    [pid_file_result(exe, env, form) for exe in (git, ngit)])
            continue
        if scenario == 7:
            compare_occupied(f"seed={seed} case=occupied-port",
                             rng.choice([False, True]), rng.choice(destinations))
            continue
        if scenario == 6:
            flags, directory = rng.choice(inetd_cases)
            compare(f"seed={seed} case=inetd", [inetd_query(exe, git, env, flags, directory)
                                              for exe in (git, ngit)])
            continue
        if scenario == 5:
            limit = rng.choice(limits)
            compare_query(f"seed={seed} case=max-connections limit={limit}",
                          options + [f"--max-connections={limit}"], "repo.git", hold=True)
            continue
        if scenario == 4:
            name, service_flags, directory, receive = rng.choice(service_options)
            compare_query(f"seed={seed} case={name}", options + service_flags,
                          directory, receive=receive)
            continue
        if scenario == 3:
            directory, folder = rng.choice(strict_paths)
            compare_query(f"seed={seed} case=strict-paths",
                          ["--base-path=" + base, "--strict-paths", folder], directory)
            continue
        if scenario == 0:
            compare_query(f"seed={seed} case=export-all", options, rng.choice(exports),
                          rng.choice([False, True]))
        elif scenario == 1:
            options.append("--base-path-relaxed")
            compare_query(f"seed={seed} case=base-path-relaxed", options,
                          rng.choice([fallback, "repo.git", "missing.git"]))
        else:
            compare_query(f"seed={seed} case=base-path", options,
                          rng.choice(["repo.git", "repo", "caf%C3%A9.git",
                                      "directory%20name.git", "missing.git"]))
    hand_count = len(syntax) + len(hand) + len(strict_paths) + 2 * len(exports) + len(service_options) + len(timeouts) + len(limits) + len(inetd_cases) + 2 * len(destinations) + len(pid_forms)
    hand_count += len(packets) * len(destinations) + len(verbose_cases) + len(interpolation) + len(user_cases) + len(whitelist)
    print(f"wire-daemon-options: {hand_count} hand cases, "
          f"{args.count} random cases, {failures} differences")
    return bool(failures)


if __name__ == "__main__":
    # The invoking shell creates the root; tests never use the checkout as a fixture.
    raise SystemExit(main())
