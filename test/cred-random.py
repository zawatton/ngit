#!/usr/bin/env python3
"""Compare the implemented credential CLI slice with Git.

Usage: cred-random.py NGIT [--seeds S[,S2|A-B]] [--seconds N] [--workers N] [--keep]
"""
import argparse
from concurrent.futures import FIRST_COMPLETED, ProcessPoolExecutor, wait
from functools import partial
import gzip
import http.server
import os
from pathlib import Path
import random
import shutil
import stat
import subprocess
import threading
import time


def command(argv, cwd, env, data=b""):
    return subprocess.run(argv, cwd=cwd,
                          env=env, input=data, stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, timeout=20, check=False)


def fresh_cwd():
    p = subprocess.run(["sh", "-c", 'cd "$(mktemp -d)" || exit 1; pwd'],
                       stdout=subprocess.PIPE, stderr=subprocess.PIPE, check=True)
    return p.stdout.decode().strip()


def tree_state(directory):
    return {os.path.relpath(os.path.join(root, name), directory):
            (stat.S_IMODE(os.stat(os.path.join(root, name)).st_mode),
             Path(root, name).read_bytes())
            for root, _, files in os.walk(directory) for name in files}


def backend_case(seed, number, git, ngit, top, env, rng):
    source = os.path.join(top, "backend-git")
    target = os.path.join(top, "backend-ngit")
    os.mkdir(source)
    fmt = rng.choice(("sha1", "sha256"))
    fixture = dict(env, GIT_AUTHOR_NAME="Fixture", GIT_AUTHOR_EMAIL="fixture@example.test",
                   GIT_COMMITTER_NAME="Fixture", GIT_COMMITTER_EMAIL="fixture@example.test",
                   GIT_AUTHOR_DATE="1700600000 +0000", GIT_COMMITTER_DATE="1700600000 +0000")
    setup = [("init", "-q", "--template=", "--initial-branch=main", "--object-format=" + fmt, "repo"),
             ("-C", "repo", "commit", "--allow-empty", "-qm", "fixture")]
    for args in setup:
        result = command([git, *args], source, fixture)
        if result.returncode:
            raise RuntimeError(f"seed={seed} backend fixture failed: {result.stderr!r}")
    shutil.copytree(source, target)
    cgi = dict(fixture, GIT_PROJECT_ROOT=".", GIT_HTTP_EXPORT_ALL="1",
               PATH_INFO="/repo/info/refs", REQUEST_METHOD="GET")
    cgi.pop("GIT_PROTOCOL", None)
    cgi.pop("REMOTE_USER", None)
    content = b""
    options = []
    kind = rng.choice(("head", "refs", "packs", "v0", "v2", "receive", "denied", "gzip", "method"))
    if kind == "head":
        cgi["PATH_INFO"] = "/repo/HEAD"
    elif kind == "packs":
        cgi["PATH_INFO"] = "/repo/objects/info/packs"
    elif kind in ("v0", "v2"):
        cgi["QUERY_STRING"] = "service=git-upload-pack"
        cgi["HTTP_GIT_PROTOCOL"] = "version=" + kind[1:]
    elif kind in ("receive", "denied"):
        cgi["QUERY_STRING"] = "service=git-receive-pack"
        if kind == "receive":
            cgi["REMOTE_USER"] = "fixture"
    elif kind == "gzip":
        capability = ("object-format=" + fmt + "\n").encode()
        request = b"0014command=ls-refs\n" + f"{len(capability) + 4:04x}".encode() + capability + b"00010000"
        content = gzip.compress(request, mtime=0)
        cgi.update(REQUEST_METHOD="POST", PATH_INFO="/repo/git-upload-pack",
                   CONTENT_TYPE="application/x-git-upload-pack-request",
                   HTTP_CONTENT_ENCODING="gzip", HTTP_GIT_PROTOCOL="version=2",
                   CONTENT_LENGTH=str(len(content)))
    elif kind == "method":
        cgi.update(REQUEST_METHOD="PUT", SERVER_PROTOCOL="HTTP/1.1")
        options = [rng.choice(("-h", "--unknown", "argument"))]
    a = command([git, "http-backend", *options], source, cgi, content)
    b = command([ngit, "http-backend", *options], target, cgi, content)
    passed = (a.returncode, a.stdout, a.stderr, tree_state(source)) == (
        b.returncode, b.stdout, b.stderr, tree_state(target))
    if not passed:
        print(f"FAIL seed={seed} case={number} http-backend/{kind}/{fmt} status="
              f"{a.returncode}/{b.returncode} stdout-bytes={len(a.stdout)}/{len(b.stdout)} "
              f"stderr-bytes={len(a.stderr)}/{len(b.stderr)}", flush=True)
    return int(not passed)


class StaticRepositoryHandler(http.server.SimpleHTTPRequestHandler):
    def log_message(self, *_args):
        pass


def dumb_http_case(seed, number, git, ngit, top, env, rng):
    root = Path(top, "dumb-http")
    root.mkdir()
    fmt = rng.choice(("sha1", "sha256"))
    fixture = dict(env, GIT_AUTHOR_NAME="Fixture", GIT_AUTHOR_EMAIL="fixture@example.test",
                   GIT_COMMITTER_NAME="Fixture", GIT_COMMITTER_EMAIL="fixture@example.test",
                   GIT_AUTHOR_DATE="1700600000 +0000", GIT_COMMITTER_DATE="1700600000 +0000",
                   NO_PROXY="127.0.0.1", no_proxy="127.0.0.1")

    def reference(cwd, *args):
        result = command([git, *args], cwd, fixture)
        if result.returncode:
            raise RuntimeError(f"seed={seed} dumb HTTP fixture failed: {result.stderr!r}")
        return result.stdout

    def state(directory):
        tracked = {}
        for path in directory.iterdir():
            if path.name != ".git" and path.is_file():
                tracked[path.name] = path.read_bytes()
        return (
            reference(directory, "for-each-ref", "--format=%(refname) %(objectname)"),
            reference(directory, "cat-file", "--batch-all-objects", "--batch-check="
                      "%(objectname) %(objecttype) %(objectsize)"),
            reference(directory, "ls-files", "--stage", "-z"),
            tracked,
        )

    reference(root, "init", "-qb", "main", "--template=", "--object-format=" + fmt, "source")
    source = root / "source"
    (source / "日本語 file").write_bytes(rng.randbytes(24))
    reference(source, "add", ".")
    reference(source, "commit", "-qm", "fixture")
    oid = reference(source, "rev-parse", "HEAD").decode().strip()
    reference(root, "clone", "-q", "--bare", "--template=", "source", "repo")
    layout = rng.choice(("loose", "pack", "alternates"))
    remote = root / "repo"
    if layout == "pack":
        reference(remote, "repack", "-ad")
    elif layout == "alternates":
        reference(root, "clone", "-q", "--bare", "--shared", "--template=", "repo", "alt")
        remote = root / "alt"
        (remote / "objects/info/alternates").write_text("../../repo/objects\n", encoding="ascii")
    reference(remote, "update-server-info")
    operation = rng.choice(("ls-remote", "clone", "fetch", "http-fetch"))
    handler = partial(StaticRepositoryHandler, directory=str(root))
    with http.server.ThreadingHTTPServer(("127.0.0.1", 0), handler) as server:
        thread = threading.Thread(target=server.serve_forever, kwargs={"poll_interval": 0.04})
        thread.start()
        results = []
        try:
            url = f"http://127.0.0.1:{server.server_port}/{remote.name}"
            for name, program in (("expected", git), ("actual", ngit)):
                folder = root / name
                if operation in ("fetch", "http-fetch"):
                    reference(root, "init", "-qb", "main", "--template=", "--object-format=" + fmt, name)
                args = {
                    "ls-remote": [url],
                    "clone": ["-q", "--template=", url, name],
                    "fetch": ["-q", url, "refs/heads/main:refs/heads/fetched"],
                    "http-fetch": ["-a", "-w", "heads/fetched", oid, url],
                }[operation]
                cwd = folder if operation in ("fetch", "http-fetch") else root
                options = ["-c", "http.followRedirects=true"] if layout == "alternates" and seed % 2 else []
                result = command([program, *options, operation, *args], cwd, fixture)
                contents = state(folder) if result.returncode == 0 and folder.is_dir() else None
                results.append((result.returncode, result.stdout, result.stderr, contents))
        finally:
            server.shutdown()
            thread.join()
    mismatch = results[0] != results[1]
    if mismatch:
        print(f"FAIL seed={seed} case={number} dumb-http/{operation}/{layout}/{fmt} "
              f"status={results[0][0]}/{results[1][0]} stderr={results[0][2]!r}/{results[1][2]!r}",
              flush=True)
    return int(mismatch)


def cookie_case(seed, number, git, ngit, top, env):
    exchanges = []
    save = seed % 3 != 0

    class CookieHandler(http.server.BaseHTTPRequestHandler):
        def log_message(self, *_args):
            pass

        def do_GET(self):
            exchanges.append((self.path, self.headers.get("Cookie")))
            self.send_response(200)
            if self.path.startswith("/repo/info/refs"):
                self.send_header("Set-Cookie", "fixture=b; Path=/repo; HttpOnly")
                self.send_header("Set-Cookie", "second=c; Path=/")
                body = f"{seed:040x}\trefs/heads/main\n".encode()
            else:
                body = b"ref: refs/heads/main\n"
            self.end_headers()
            self.wfile.write(body)

    with http.server.ThreadingHTTPServer(("127.0.0.1", 0), CookieHandler) as server:
        thread = threading.Thread(target=server.serve_forever, kwargs={"poll_interval": 0.04})
        thread.start()
        results = []
        try:
            url = f"http://127.0.0.1:{server.server_port}/repo"
            for label, program in (("git", git), ("ngit", ngit)):
                path = Path(top, label + ".jar")
                if seed % 4 < 2:
                    initial = "127.0.0.1\tFALSE\t/\tFALSE\t0\tinitial\ta\n"
                elif seed % 4 == 2:
                    initial = "Set-Cookie: initial=a; Domain=127.0.0.1; Path=/\n"
                else:
                    initial = "Set-Cookie: initial=a\n"
                path.write_text(initial, encoding="ascii")
                path.chmod(0o600)
                scope = "http." + url if seed % 2 else "http"
                options = ["-c", f"{scope}.cookieFile={path}",
                           "-c", f"{scope}.saveCookies={str(save).lower()}"]
                exchanges.clear()
                result = command([program, *options, "ls-remote", url], top,
                                 dict(env, NO_PROXY="127.0.0.1", no_proxy="127.0.0.1"))
                results.append((result.returncode, result.stdout, result.stderr,
                                tuple(exchanges), path.read_bytes(), stat.S_IMODE(path.stat().st_mode)))
        finally:
            server.shutdown()
            thread.join()
    mismatch = results[0] != results[1] or results[0][0] != 0
    if mismatch:
        print(f"FAIL seed={seed} case={number} http/cookie-file/save={save} "
              f"status={results[0][0]}/{results[1][0]} stderr-bytes="
              f"{len(results[0][2])}/{len(results[1][2])}", flush=True)
    return int(mismatch)


def store_transaction_case(seed, number, git, ngit, top, env):
    results = []
    old = b"https://fixture:old@fixture.invalid/folder\n"
    inherited = b"https://fixture:secondary@secondary.invalid\n"
    account = b"protocol=https\nhost=fixture.invalid\npath=folder\nusername=fixture\n"
    commands = [
        ("get", b"host=secondary.invalid\n\n"),
        ("store", account + b"password=made-up-new\n\n"),
        ("get", account + b"\n"),
        ("erase", account + b"\n"),
    ]
    for name, program in (("expected", git), ("actual", ngit)):
        home = Path(top, "store-update-" + name)
        config = home / ".config" / "git"
        config.mkdir(parents=True, mode=0o700)
        first, second = home / ".git-credentials", config / "credentials"
        first.write_bytes(old)
        second.write_bytes(inherited + old)
        for file in (first, second):
            file.chmod(0o600)
        states = []
        for operation, fields in commands:
            result = command([program, "credential-store", operation], top, dict(env, HOME=str(home)), fields)
            states.append((result.returncode, result.stdout, result.stderr,
                           first.read_bytes(), second.read_bytes(), stat.S_IMODE(first.stat().st_mode)))
        results.append(states)
    failures = 0
    for offset, (a, b) in enumerate(zip(*results)):
        if a != b:
            failures += 1
            print(f"FAIL seed={seed} case={number + offset} credential-store/{commands[offset][0]} "
                  f"status={a[0]}/{b[0]} stdout-bytes={len(a[1])}/{len(b[1])}", flush=True)
    return failures


def one_seed(seed, ngit, keep, count):
    rng = random.Random(seed)
    top = fresh_cwd()
    os.chmod(top, 0o700)
    home = os.path.join(top, "home")
    os.mkdir(home, 0o700)
    env = dict(os.environ, HOME=home, GIT_CONFIG_GLOBAL="/dev/null",
               GIT_CONFIG_NOSYSTEM="1", LC_ALL="C", GIT_PAGER="cat",
               GIT_TERMINAL_PROMPT="0", NGIT_NO_IMAGE="1")
    for key in tuple(env):
        if key.startswith("GIT_CONFIG_") and key not in ("GIT_CONFIG_GLOBAL", "GIT_CONFIG_NOSYSTEM"):
            del env[key]
    for key in ("GIT_ASKPASS", "SSH_ASKPASS", "GIT_DIR", "GIT_WORK_TREE", "GIT_COMMON_DIR",
                "GIT_CONFIG", "GIT_EXEC_PATH", "XDG_CONFIG_HOME", "XDG_CACHE_HOME"):
        env.pop(key, None)
    helper = os.path.join(top, "helper")
    with open(helper, "w", encoding="utf-8") as stream:
        stream.write("#!/bin/sh\nif [ \"$1\" = get ]; then\n"
                     "  printf '%s\\n' 'username=fixture-user' 'password=made-up-password'\n"
                     "fi\n")
    os.chmod(helper, 0o700)
    extended_helper = os.path.join(top, "extended-helper")
    with open(extended_helper, "w", encoding="utf-8") as stream:
        stream.write("#!/bin/sh\nif [ \"$1\" = get ]; then\n"
                     "  printf '%s\\n' 'capability[]=authtype' 'authtype=Bearer' "
                     "'credential=fixture-token' 'oauth_refresh_token=made-up-refresh' "
                     "'ephemeral=1' 'continue=1' 'state[]=state-one' 'wwwauth[]=Bearer'\n"
                     "fi\n")
    os.chmod(extended_helper, 0o700)
    helper_command = ["-c", "credential.helper=" + helper, "credential", "fill"]
    extended_command = ["-c", "credential.helper=" + extended_helper, "credential", "fill"]
    cases = [(["credential", "capability"], b""),
             (["credential", "-h"], b""),
             (["credential", "capability", rng.choice(["x", "--wat", "fill"])], b""),
             (["credential", rng.choice(["bad", "", "--unknown"])], b""),
             (["credential-store", "-h"], b""),
             (["credential-store", rng.choice(["bad", "--wat", "--file"])], b""),
             (["credential-store", "--no-fi", "store"],
              b"protocol=https\nhost=disabled.invalid\nusername=fixture-user\npassword=made-up-password\n\n"),
             (["credential-cache--daemon", "-h"], b""),
             (["credential-cache--daemon", "--wat"], b""),
             (["credential-cache--daemon", "relative"], b""),
             (["credential-cache", "-h"], b""),
             (["credential-cache", "--wat", "get"], b""),
             (["credential-cache", "--time", "1", "--no-soc", "exit"], b""),
             (["credential-cache", ("--t=-1", "--timeout=junk", "--t=", "--no-timeout=1")[seed % 4], "exit"], b""),
             (["credential-cache", "--socket"], b""),
             (["credential-cache", "exit"], b""),
             (["credential-cache"], b""),
             (helper_command, b"protocol=https\nhost=helper.invalid\n\n"),
             (extended_command, b"protocol=https\nhost=extended.invalid\ncapability[]=authtype\n\n")]
    for _ in range(max(0, count - len(cases))):
        operation = rng.choice(["fill", "approve", "reject"])
        host = rng.choice(["example.invalid", "localhost", "a.b.invalid"])
        request = ("protocol=https\nhost=" + host + "\n").encode()
        if rng.randrange(2):
            request += b"username=fixture-user\npassword=made-up-password\n"
        cases.append((["credential", operation], request + b"\n"))
    failures = 0
    git = shutil.which("git")
    if not git:
        raise RuntimeError("git not found in PATH")
    askpass = os.path.join(top, "askpass")
    with open(askpass, "w", encoding="utf-8") as stream:
        stream.write("#!/bin/sh\ncase \"$1\" in\n"
                     "  \"Username for \"*) printf 'ask-user\\n';;\n"
                     "  \"Password for \"*) printf 'made-up-askpass\\n';;\n"
                     "  *) exit 1;;\nesac\n")
    os.chmod(askpass, 0o700)
    prompt_sources = [
        (["-c", "core.askPass=/nonexistent"], {"GIT_ASKPASS": askpass}),
        (["-c", "core.askPass=" + askpass], {"SSH_ASKPASS": "/nonexistent"}),
        ([], {"SSH_ASKPASS": askpass}),
        (["-c", "credential.interactive=false"], {"GIT_ASKPASS": askpass}),
        ([], {}),
    ]
    options, prompt_env = rng.choice(prompt_sources)
    cases.append((options + ["credential", "fill"], b"url=https://askpass.invalid/r\n\n"))
    for number, (args, data) in enumerate(cases, 1):
        case_env = dict(env, **prompt_env) if number == len(cases) else env
        expected = command([git, *args], top, case_env, data)
        actual = command([ngit, *args], top, case_env, data)
        if (expected.returncode, expected.stdout, expected.stderr) != (
                actual.returncode, actual.stdout, actual.stderr):
            failures += 1
            expected_keys = [line.split(b"=", 1)[0].decode("ascii", "replace")
                             for line in expected.stdout.splitlines() if b"=" in line]
            actual_keys = [line.split(b"=", 1)[0].decode("ascii", "replace")
                           for line in actual.stdout.splitlines() if b"=" in line]
            safe_expected_error = expected.stderr.decode("utf-8", "replace")
            safe_actual_error = actual.stderr.decode("utf-8", "replace")
            for line in data.decode("utf-8", "replace").splitlines():
                if "=" in line:
                    value = line.split("=", 1)[1]
                    if value:
                        safe_expected_error = safe_expected_error.replace(value, "<field>")
                        safe_actual_error = safe_actual_error.replace(value, "<field>")
            print("FAIL seed=%d case=%d command=%s status=%d/%d keys=%s/%s stderr-bytes=%d/%d"
                  % (seed, number, args[1] if len(args) > 1 else "<no-action>", expected.returncode, actual.returncode,
                     expected_keys, actual_keys, len(expected.stderr), len(actual.stderr)))
            if safe_expected_error != safe_actual_error:
                print("  stderr git=%r ngit=%r" % (safe_expected_error, safe_actual_error))
    store_user = rng.choice(["fixture-user", "name with space", "caf\u00e9", "u%name", "u:ser@x"])
    store_password = "made-up-" + str(rng.randrange(100000))
    store_request = ("protocol=https\nhost=store.invalid\nusername=" + store_user +
                     "\npassword=" + store_password + "\n\n").encode("utf-8")
    git_file = os.path.join(top, "git-credentials")
    ngit_file = os.path.join(top, "ngit-credentials")
    file_option = rng.choice(["--file", "--fil", "--file="])
    for offset, operation in enumerate(("store", "get", "erase"), len(cases) + 1):
        git_opts = ([file_option + git_file] if file_option.endswith("=") else
                    [file_option, git_file])
        ngit_opts = ([file_option + ngit_file] if file_option.endswith("=") else
                     [file_option, ngit_file])
        expected = command([git, "credential-store", *git_opts, operation],
                           top, env, store_request)
        actual = command([ngit, "credential-store", *ngit_opts, operation],
                         top, env, store_request)
        def state(path):
            if not os.path.exists(path):
                return None, None
            return open(path, "rb").read(), stat.S_IMODE(os.stat(path).st_mode)
        def redacted_state(path):
            data, mode = state(path)
            if data is None:
                return None
            lines = []
            for line in data.decode("utf-8", "replace").splitlines():
                if "://" in line and "@" in line:
                    prefix, rest = line.split("://", 1)
                    userinfo, suffix = rest.split("@", 1)
                    user, colon, _ = userinfo.partition(":")
                    line = prefix + "://" + user + (colon + "<password>" if colon else "") + "@" + suffix
                lines.append(line)
            return lines, mode
        if ((expected.returncode, expected.stdout, expected.stderr, state(git_file)) !=
                (actual.returncode, actual.stdout, actual.stderr, state(ngit_file))):
            failures += 1
            print("FAIL seed=%d case=%d command=credential-store-%s" %
                  (seed, offset, operation))
            print("  status=%d/%d stdout-bytes=%d/%d state=%s/%s"
                  % (expected.returncode, actual.returncode, len(expected.stdout),
                     len(actual.stdout),
                     None if state(git_file)[0] is None else
                     (len(state(git_file)[0]), state(git_file)[1]),
                     None if state(ngit_file)[0] is None else
                     (len(state(ngit_file)[0]), state(ngit_file)[1])))
            print("  redacted=%s/%s" % (redacted_state(git_file), redacted_state(ngit_file)))
            if expected.stderr != actual.stderr:
                print("  stderr git=%r ngit=%r" % (expected.stderr.decode("utf-8", "replace"),
                                                      actual.stderr.decode("utf-8", "replace")))
    multi_git = [os.path.join(top, "git-multi-%d" % n) for n in (1, 2)]
    multi_ngit = [os.path.join(top, "ngit-multi-%d" % n) for n in (1, 2)]
    multi_git_args = [git, "credential-store", "--file", multi_git[0], "--file", multi_git[1], "store"]
    multi_ngit_args = [ngit, "credential-store", "--file", multi_ngit[0], "--file", multi_ngit[1], "store"]
    expected = command(multi_git_args, top, env, store_request)
    actual = command(multi_ngit_args, top, env, store_request)
    if ((expected.returncode, expected.stdout, expected.stderr,
         [state(path) for path in multi_git]) !=
            (actual.returncode, actual.stdout, actual.stderr,
             [state(path) for path in multi_ngit])):
        failures += 1
        print("FAIL seed=%d case=%d command=credential-store-multiple-files" %
              (seed, len(cases) + 4))
        print("  status=%d/%d files=%s/%s" %
              (expected.returncode, actual.returncode,
               [None if state(path)[0] is None else (len(state(path)[0]), state(path)[1]) for path in multi_git],
               [None if state(path)[0] is None else (len(state(path)[0]), state(path)[1]) for path in multi_ngit]))
    xdg_git = os.path.join(top, "xdg-git")
    xdg_ngit = os.path.join(top, "xdg-ngit")
    xdg_git_home = os.path.join(top, "xdg-git-home")
    xdg_ngit_home = os.path.join(top, "xdg-ngit-home")
    os.mkdir(xdg_git_home, 0o700)
    os.mkdir(xdg_ngit_home, 0o700)
    for xdg_root in (xdg_git, xdg_ngit):
        os.makedirs(os.path.join(xdg_root, "git"), mode=0o700)
        credentials = os.path.join(xdg_root, "git", "credentials")
        fd = os.open(credentials, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600)
        os.close(fd)
    expected_env = dict(env, HOME=xdg_git_home, XDG_CONFIG_HOME=xdg_git)
    actual_env = dict(env, HOME=xdg_ngit_home, XDG_CONFIG_HOME=xdg_ngit)
    expected = command([git, "credential-store", "store"], top, expected_env, store_request)
    actual = command([ngit, "credential-store", "store"], top, actual_env, store_request)
    expected_files = [state(os.path.join(xdg_git, "git", "credentials")),
                      state(os.path.join(xdg_git_home, ".git-credentials"))]
    actual_files = [state(os.path.join(xdg_ngit, "git", "credentials")),
                    state(os.path.join(xdg_ngit_home, ".git-credentials"))]
    if ((expected.returncode, expected.stdout, expected.stderr, expected_files) !=
            (actual.returncode, actual.stdout, actual.stderr, actual_files)):
        failures += 1
        print("FAIL seed=%d case=%d command=credential-store-xdg" %
              (seed, len(cases) + 5))
        print("  status=%d/%d files=%s/%s" % (expected.returncode, actual.returncode,
                                             [(None if b is None else (len(b), m)) for b, m in expected_files],
                                             [(None if b is None else (len(b), m)) for b, m in actual_files]))
    fallback_git_home = os.path.join(top, "fallback-git-home")
    fallback_ngit_home = os.path.join(top, "fallback-ngit-home")
    os.mkdir(fallback_git_home, 0o700)
    os.mkdir(fallback_ngit_home, 0o700)
    fallback_git_env = dict(env, HOME=fallback_git_home,
                            XDG_CONFIG_HOME=os.path.join(top, "xdg-no-file-git"))
    fallback_ngit_env = dict(env, HOME=fallback_ngit_home,
                             XDG_CONFIG_HOME=os.path.join(top, "xdg-no-file-ngit"))
    expected = command([git, "credential-store", "store"], top, fallback_git_env, store_request)
    actual = command([ngit, "credential-store", "store"], top, fallback_ngit_env, store_request)
    fallback_git_file = os.path.join(fallback_git_home, ".git-credentials")
    fallback_ngit_file = os.path.join(fallback_ngit_home, ".git-credentials")
    if ((expected.returncode, expected.stdout, expected.stderr, state(fallback_git_file)) !=
            (actual.returncode, actual.stdout, actual.stderr, state(fallback_ngit_file))):
        failures += 1
        print("FAIL seed=%d case=%d command=credential-store-home-fallback" %
              (seed, len(cases) + 6))
    disabled_git_home = os.path.join(top, "disabled-git-home")
    disabled_ngit_home = os.path.join(top, "disabled-ngit-home")
    os.mkdir(disabled_git_home, 0o700)
    os.mkdir(disabled_ngit_home, 0o700)
    disabled_git_env = dict(env, HOME=disabled_git_home)
    disabled_ngit_env = dict(env, HOME=disabled_ngit_home)
    expected = command([git, "credential-store", "--no-fi", "store"],
                       top, disabled_git_env, store_request)
    actual = command([ngit, "credential-store", "--no-fi", "store"],
                     top, disabled_ngit_env, store_request)
    if ((expected.returncode, expected.stdout, expected.stderr,
         state(os.path.join(disabled_git_home, ".git-credentials"))) !=
            (actual.returncode, actual.stdout, actual.stderr,
             state(os.path.join(disabled_ngit_home, ".git-credentials")))):
        failures += 1
        print("FAIL seed=%d case=%d command=credential-store-no-file" %
              (seed, len(cases) + 7))
    lock_git_dir = os.path.join(top, "lock-git")
    lock_ngit_dir = os.path.join(top, "lock-ngit")
    os.mkdir(lock_git_dir, 0o700)
    os.mkdir(lock_ngit_dir, 0o700)
    for directory in (lock_git_dir, lock_ngit_dir):
        with open(os.path.join(directory, "credentials.lock"), "wb") as stream:
            stream.write(b"held\n")
        os.chmod(os.path.join(directory, "credentials.lock"), 0o600)
    expected = command([git, "credential-store", "--file", "credentials", "store"],
                       lock_git_dir, env, store_request)
    actual = command([ngit, "credential-store", "--file", "credentials", "store"],
                     lock_ngit_dir, env, store_request)
    if ((expected.returncode, expected.stdout, expected.stderr, state(os.path.join(lock_git_dir, "credentials.lock"))) !=
            (actual.returncode, actual.stdout, actual.stderr, state(os.path.join(lock_ngit_dir, "credentials.lock")))):
        failures += 1
        print("FAIL seed=%d case=%d command=credential-store-lock" % (seed, len(cases) + 8))
        print("  status=%d/%d stderr=%r/%r" %
              (expected.returncode, actual.returncode,
               expected.stderr.decode("utf-8", "replace"),
               actual.stderr.decode("utf-8", "replace")))
    failures += backend_case(seed, len(cases) + 8, git, ngit, top, env, rng)
    failures += dumb_http_case(seed, len(cases) + 9, git, ngit, top, env, rng)
    failures += cookie_case(seed, len(cases) + 10, git, ngit, top, env)
    failures += store_transaction_case(seed, len(cases) + 11, git, ngit, top, env)
    if failures and keep:
        print("kept seed=%d folder=%s" % (seed, top))
    else:
        shutil.rmtree(top)
    return len(cases) + 14, failures


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("ngit")
    parser.add_argument("--seeds", default="1")
    parser.add_argument("--seconds", type=float, default=0)
    parser.add_argument("--cases", type=int, default=12)
    parser.add_argument("--workers", type=int, default=1)
    parser.add_argument("--keep", action="store_true")
    args = parser.parse_args()
    seeds = []
    for part in args.seeds.split(","):
        lo, _, hi = part.partition("-")
        seeds.extend(range(int(lo), int(hi or lo) + 1))
    if not seeds or args.cases < 1:
        print("0 cases; provide at least one seed and a positive --cases")
        return 1
    ngit = os.path.abspath(args.ngit)
    if args.workers < 1:
        parser.error("--workers must be positive")
    deadline = time.monotonic() + args.seconds if args.seconds else None
    total = failed = n = submitted = 0
    with ProcessPoolExecutor(max_workers=args.workers) as pool:
        pending = {}
        while True:
            while len(pending) < args.workers:
                if deadline is not None:
                    if time.monotonic() >= deadline:
                        break
                elif submitted >= len(seeds):
                    break
                seed = seeds[submitted] if submitted < len(seeds) else seeds[-1] + submitted - len(seeds) + 1
                pending[pool.submit(one_seed, seed, ngit, args.keep, args.cases)] = seed
                submitted += 1
            if not pending:
                break
            done, _ = wait(pending, return_when=FIRST_COMPLETED)
            for future in done:
                seed = pending.pop(future)
                cases, bad = future.result()
                n += 1
                total += cases
                failed += bad
                print(f"seed={seed} cases={cases} differences={bad}", flush=True)
    print("%d seeds, %d cases, %d differences" % (n, total, failed))
    return int(not total or bool(failed))


if __name__ == "__main__":
    raise SystemExit(main())
