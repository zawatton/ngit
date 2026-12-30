#!/usr/bin/env python3
"""Compare protocol v2 packfile URI transfers with a local HTTP endpoint."""

import argparse
from http.server import SimpleHTTPRequestHandler, ThreadingHTTPServer
import os
from pathlib import Path
import random
import re
import select
import shutil
import subprocess
import sys


def serve_http():
    class Handler(SimpleHTTPRequestHandler):
        def do_GET(self):
            if self.path == "/redirect":
                self.send_response(302)
                self.send_header("Location", "/side-0.pack")
                self.end_headers()
            else:
                super().do_GET()

        def log_message(self, *_):
            pass

    with ThreadingHTTPServer(("127.0.0.1", 0), Handler) as server:
        print(server.server_port, flush=True)
        server.serve_forever()


def serve_upload():
    root = Path(os.environ["WIRE_ROOT"])
    fmt = os.environ["WIRE_HASH"]
    width = 20 if fmt == "sha1" else 32
    case = os.environ["WIRE_CASE"]
    base = os.environ["WIRE_HTTP"]
    reader, writer = sys.stdin.buffer, sys.stdout.buffer

    def packet(data):
        if isinstance(data, str):
            data = data.encode("ascii")
        writer.write(f"{len(data) + 4:04x}".encode() + data)

    def flush():
        writer.write(b"0000")
        writer.flush()

    def read_request():
        request = []
        while head := reader.read(4):
            size = int(head, 16)
            if size == 0:
                break
            if size > 1:
                request.append(reader.read(size - 4).rstrip(b"\n"))
        return request

    for line in ("version 2", "agent=fixture/1", "ls-refs=unborn",
                 "fetch=shallow wait-for-done packfile-uris", f"object-format={fmt}"):
        packet(line + "\n")
    flush()
    while request := read_request():
        if request[0] == b"command=ls-refs":
            tip = (root / "tip").read_text().strip()
            packet(f"{tip} HEAD symref-target:refs/heads/main\n")
            packet(f"{tip} refs/heads/main\n")
            flush()
        elif request[0] == b"command=fetch":
            (root / os.environ["WIRE_REQUEST"]).write_bytes(b"\n".join(request))
            packet("packfile-uris\n")
            for pack in sorted(root.glob("side-*.pack")):
                checksum = pack.read_bytes()[-width:].hex()
                path = pack.name
                if case == "bad-hash":
                    checksum = "1" * len(checksum)
                if case == "missing":
                    path = "missing.pack"
                if case.startswith("redirect"):
                    path = "redirect"
                packet(f"{checksum} {base}/{path}\n")
            writer.write(b"0001")
            packet("packfile\n")
            packet(b"\x01" + (root / "empty.pack").read_bytes())
            flush()
            break


def run(argv, env, cwd=None, data=None):
    return subprocess.run(argv, env=env, cwd=cwd, input=data,
                          stdin=subprocess.DEVNULL if data is None else None,
                          capture_output=True, timeout=25)


def prepare(git, root, env, fmt, case):
    def gitrun(*args, data=None):
        result = run([git, *args], env, root, data)
        result.check_returncode()
        return result.stdout

    gitrun("init", "-q", "-b", "main", "--object-format=" + fmt, "source")
    (root / "source" / "file").write_bytes(b"first file\n")
    gitrun("-C", "source", "add", "file")
    gitrun("-C", "source", "commit", "-qm", "first")
    (root / "source" / "other").write_bytes(b"second file\n")
    gitrun("-C", "source", "add", "other")
    gitrun("-C", "source", "commit", "-qm", "second")
    (root / "tip").write_bytes(gitrun("-C", "source", "rev-parse", "HEAD"))
    inventory = gitrun("-C", "source", "rev-list", "--objects", "HEAD").splitlines()
    oids = [entry.split(b" ", 1)[0] for entry in inventory]
    groups = (oids[::2], oids[1::2]) if case == "several" else (oids,)
    for i, group in enumerate(groups):
        pack = gitrun("-C", "source", "pack-objects", "--stdout", data=b"\n".join(group) + b"\n")
        (root / f"side-{i}.pack").write_bytes(pack)
    (root / "empty.pack").write_bytes(gitrun("-C", "source", "pack-objects", "--stdout", data=b""))
    for target in ("expected", "actual"):
        gitrun("init", "-q", "-b", "main", "--object-format=" + fmt, target)


def state(git, directory, env):
    files = {}
    temporary_packs = 0
    for path in sorted((directory / ".git").rglob("*")):
        if path.is_file() and (
            path.name == "FETCH_HEAD" or "objects" in path.relative_to(directory).parts
        ):
            data = path.read_bytes()
            if path.suffix == ".keep":
                data = re.sub(rb"(?<=fetch-pack )[1-9][0-9]*", b"PID", data)
            relative = path.relative_to(directory)
            if path.parent.name == "pack" and re.fullmatch(r"tmp_pack_[A-Za-z0-9-]+", path.name):
                temporary_packs += 1
                relative = relative.with_name(f"tmp_pack_{temporary_packs}")
            files[str(relative)] = path.stat().st_mode & 0o777, data
    refs = run([git, "for-each-ref", "--format=%(refname) %(objectname)"], env, directory)
    refs.check_returncode()
    return refs.stdout, files


def compare(git, ngit, case, fmt, protocols):
    made = run(["sh", "-c", 'cd "$(mktemp -d)" || exit 1\npwd'], os.environ)
    made.check_returncode()
    root = Path(os.fsdecode(made.stdout.rstrip(b"\n")))
    home = root / "home"
    home.mkdir()
    env = dict(os.environ, HOME=str(home), GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
               GIT_ALLOW_PROTOCOL="ext:http:https", LC_ALL="C", GIT_AUTHOR_NAME="Wire",
               GIT_AUTHOR_EMAIL="wire@example.invalid", GIT_COMMITTER_NAME="Wire",
               GIT_COMMITTER_EMAIL="wire@example.invalid", WIRE_ROOT=str(root), WIRE_HASH=fmt,
               WIRE_CASE=case)
    env.setdefault("NGIT_NO_IMAGE", "1")
    try:
        prepare(git, root, env, fmt, case)
        script = str(Path(__file__).resolve())
        with subprocess.Popen([sys.executable, script, "--http"], cwd=root, env=env,
                              stdout=subprocess.PIPE, stderr=subprocess.DEVNULL) as httpd:
            try:
                if not select.select([httpd.stdout], [], [], 5)[0]:
                    raise TimeoutError("HTTP fixture did not listen")
                port = int(httpd.stdout.readline().strip())
                env["WIRE_HTTP"] = f"http://127.0.0.1:{port}"
                remote = "ext::" + " ".join(word.replace("%", "%%").replace(" ", "% ")
                                            for word in (sys.executable, script, "--upload"))
                states = []
                for binary, target in ((git, "expected"), (ngit, "actual")):
                    label = target + ".request"
                    work = root / target
                    config = ["-c", "http.followRedirects=true"] if case == "redirect-follow" else []
                    result = run([binary, "-c", "protocol.ext.allow=always",
                                  "-c", "fetch.uriprotocols=" + protocols, *config,
                                  "fetch", "--no-auto-gc", remote, "main:refs/heads/from-uri"],
                                 dict(env, WIRE_REQUEST=label), work)
                    request = (root / label).read_bytes().splitlines()
                    uri_lines = [line for line in request if line.startswith(b"packfile-uris ")]
                    states.append((result.returncode, result.stdout, result.stderr, uri_lines,
                                   state(git, work, env)))
            finally:
                if httpd.poll() is None:
                    httpd.terminate()
                    httpd.wait(timeout=5)
        expected, actual = states
        target_refs, target_files = expected[4]
        actual_refs, actual_files = actual[4]
        file_differences = sorted(name for name in target_files.keys() | actual_files.keys()
                                  if target_files.get(name) != actual_files.get(name))
        success = case in ("good", "several", "redirect-follow")
        return (expected == actual and success == (expected[0] == 0),
                f"{case} {fmt} protocols={protocols!r} "
                f"Git={expected[:4]!r} ngit={actual[:4]!r} refs_equal={target_refs == actual_refs} "
                f"files={file_differences!r}")
    finally:
        shutil.rmtree(root, ignore_errors=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("ngit")
    parser.add_argument("--seed", type=int, default=1000)
    parser.add_argument("--count", type=int, default=16)
    opts = parser.parse_args()
    git = shutil.which("git")
    if not git:
        parser.error("git was not found in PATH")
    ngit = os.path.abspath(opts.ngit)
    flavors = ("good", "missing", "bad-hash", "several", "redirect", "redirect-follow")
    formats = ("sha1", "sha256")
    failures = 0
    for flavor in flavors:
        for fmt in formats:
            ok, detail = compare(git, ngit, flavor, fmt, "http")
            if not ok:
                failures += 1
                print(detail)
    for seed in range(opts.seed, opts.seed + opts.count):
        rng = random.Random(seed)
        ok, detail = compare(git, ngit, rng.choice(flavors), rng.choice(formats),
                             rng.choice(["http", "https,http", "http,https"]))
        if not ok:
            failures += 1
            print(f"seed={seed} {detail}")
    print(f"wire-pack-uris: {len(flavors) * len(formats)} hand cases, "
          f"{opts.count} seeded cases, {failures} differences")
    return int(failures != 0)


if __name__ == "__main__":
    if sys.argv[1:] == ["--http"]:
        serve_http()
    elif sys.argv[1:] == ["--upload"]:
        serve_upload()
    else:
        raise SystemExit(main())
