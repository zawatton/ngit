#!/usr/bin/env python3
"""Table-driven credential and HTTP plumbing comparisons against Git."""
import argparse
import contextlib
import functools
import gzip
import http.server
import os
from pathlib import Path
import re
import shutil
import stat
import subprocess
import threading

REQUEST = b"protocol=https\nhost=fixture.invalid\n\n"
SECRET = b"protocol=https\nhost=fixture.invalid\nusername=sample\npassword=fictional-pass\n\n"
TOKEN_CONTEXT = b"protocol=https\nhost=fixture.invalid\ncapability[]=authtype\n"
TOKEN = TOKEN_CONTEXT + b"authtype=Bearer\ncredential=fixture-actual\n\n"

# Each row names the manual page's command, arguments, and the input fixture.
CASES = {
    "credential": [
        ("help", "-h", ""), ("long help", "--help", ""), ("installed manual viewer", "--help", "fake-man"), ("no action", "", ""),
        ("capability", "capability", ""), ("extra argument", "capability extra", ""),
        ("unknown option", "--invalid", ""), ("end of options", "-- fill", "request"),
        ("missing stdin", "fill", ""), ("empty stdin", "fill", "blank"),
        ("incomplete fill", "fill", "request"), ("complete fill", "fill", "secret"),
        ("approval", "approve", "secret"), ("empty approval", "approve", ""),
        ("rejection", "reject", "secret"), ("empty rejection", "reject", ""),
        ("unknown action", "fi", "secret"), ("missing protocol", "fill", "host"),
        ("missing host", "fill", "protocol"), ("non HTTP path", "fill", "ssh"),
        ("expiry metadata", "fill", "expiry"), ("capability fields", "fill", "capability"),
        ("malformed record", "fill", "malformed"), ("explicit blank password", "fill", "empty-pass"),
    ],
    "credential-store": [
        ("help", "-h", ""), ("no action", "", ""), ("default get", "get", "request"),
        ("default store", "store", "secret"), ("default erase", "erase", "secret"),
        ("missing input get", "get", ""), ("empty input store", "store", "blank"),
        ("missing password", "store", "request"), ("unknown action", "other", "secret"),
        ("extra operand", "get other", "request"), ("unknown option", "--invalid get", ""),
        ("unknown short option", "-x get", ""), ("missing file value", "--file", ""),
        ("empty file value", "--file= get", "request"),
        ("empty store destination", "--file= store", "secret"),
        ("empty erase destination", "--file= erase", "secret"), ("file flag", "--file credentials store", "secret"),
        ("file assignment", "--file=credentials store", "secret"), ("file prefix", "--f=credentials store", "secret"),
        ("file negation", "--file=ignore --no-file store", "secret"),
        ("negation value", "--no-file=credentials get", ""), ("missing parent", "--file missing/credentials store", "secret"),
        ("multiple files", "--file first --file second store", "secret"),
        ("end of options", "--file credentials -- store", "secret"),
        ("get by host", "--file seeded get", "host"), ("erase by host", "--file seeded erase", "host"),
        ("update an entry", "--file seeded store", "secret"),
        ("UTF-8 filename", "--file=日本語 store", "secret"),
    ],
    "credential-cache": [
        ("help", "-h", ""), ("no action", "", ""), ("get missing cache", "get", "request"),
        ("erase missing cache", "erase", "secret"), ("exit missing cache", "exit", ""),
        ("explicit socket", "--socket={case}/cache/socket exit", ""),
        ("socket prefix", "--s={case}/cache/socket exit", ""), ("empty socket", "--socket= exit", ""),
        ("missing socket value", "--socket", ""), ("relative socket", "--socket=relative get", "request"),
        ("timeout", "--timeout=20 exit", ""), ("timeout prefix", "--t=1 exit", ""),
        ("negative timeout", "--timeout=-1 exit", ""), ("empty timeout", "--timeout= exit", ""),
        ("bad timeout", "--timeout=bad exit", ""), ("missing timeout value", "--timeout", ""),
        ("no timeout", "--no-timeout exit", ""), ("no socket", "--no-socket exit", ""),
        ("negation value", "--no-timeout=5 exit", ""), ("unknown option", "--unknown get", ""), ("ambiguous negation", "--no- exit", ""),
        ("unknown action", "other", ""), ("extra operand", "exit extra", ""),
        ("end of options", "-- exit", ""), ("socket with no parent", "--socket={case}/unknown/socket get", "request"),
        ("live store", "--socket={socket} store", "secret"),
        ("live get", "--socket={socket} get", "request"),
        ("live erase", "--socket={socket} erase", "secret"),
        ("live exit", "--socket={socket} exit", ""),
    ],
    "credential-cache--daemon": [
        ("help", "-h", ""), ("no socket", "", ""), ("relative socket", "relative", ""),
        ("extra socket", "one two", ""), ("unknown option", "--invalid relative", ""),
        ("debug option", "--debug {listen}", ""), ("debug prefix", "--deb {listen}", ""),
        ("no debug", "--no-debug {listen}", ""), ("end of options", "-- {listen}", ""), ("extra operand", "{listen} ignored", ""),
        ("insecure directory", "{case}/insecure/socket", ""),
    ],
    "http-fetch": [
        ("help", "-h", ""), ("no operands", "", ""), ("one operand", "{url}", ""),
        ("too many operands", "{oid} {url} extra", ""), ("unknown option", "--unknown {oid} {url}", ""),
        ("unknown short option", "-x {oid} {url}", ""), ("end of options", "-- {oid} {url}", ""),
        ("commit", "-c {oid} {url}", ""), ("tree", "-t {oid} {url}", ""),
        ("all", "-a {oid} {url}", ""), ("verbose", "-v {oid} {url}", ""),
        ("recover", "--recover {oid} {url}", ""), ("write ref", "-w heads/fetched {oid} {url}", ""),
        ("missing write ref", "-w", ""), ("invalid object name", "nonsense {url}", ""),
        ("missing object", "{null} {url}", ""), ("branch name", "refs/heads/main {url}", ""),
        ("stdin absent", "--stdin {url}", ""), ("stdin empty", "--stdin {url}", "blank"),
        ("stdin commit", "--stdin {url}", "oid"), ("stdin multiple requests", "--stdin {url}", "oids"),
        ("stdin superfluous operand", "--stdin {oid} {url}", ""),
        ("packfile invalid", "--packfile=bad {url}/bulk.pack", ""),
        ("packfile no index args", "--packfile={pack} {url}/bulk.pack", ""),
        ("packfile index args", "--packfile={pack} --index-pack-arg=index-pack --index-pack-arg=--stdin {url}/bulk.pack", ""),
        ("packfile missing output folder", "--packfile={pack} --index-pack-arg=index-pack --index-pack-arg=--stdin --index-pack-arg=-o --index-pack-arg=missing/pack.idx {url}/bulk.pack", ""),
    ],
    "http-backend": [
        ("help with no CGI environment", "-h", ""), ("no CGI environment", "", ""),
        ("unknown option", "--unknown", "cgi"), ("end of options", "--", "cgi"),
        ("dumb refs", "", "cgi"), ("HEAD resource", "", "cgi-head"),
        ("HEAD method", "", "cgi-head-method"), ("unsupported method", "", "cgi-put"),
        ("unexported repository", "", "cgi-unexported"), ("missing repository", "", "cgi-missing"),
        ("alternate translated path", "", "cgi-translated"),
        ("linked worktree HEAD", "", "cgi-linked"), ("upload discovery", "", "cgi-upload"),
        ("v2 discovery", "", "cgi-v2"), ("receive discovery anonymous", "", "cgi-receive"),
        ("receive discovery authenticated", "", "cgi-user"),
        ("disabled getanyfile", "", "cgi-no-files"), ("disabled uploadpack", "", "cgi-no-upload"),
        ("disabled receivepack", "", "cgi-no-receive"), ("missing request type", "", "cgi-post"),
        ("gzip upload request", "", "cgi-gzip"), ("unknown service", "", "cgi-unknown"),
    ],
}

# Cross the synopsis actions with alternate, documented spellings and inputs.
# Giving each row its own name makes failures reproducible with --match.
CASES["credential"].extend(
    (f"{action} with {fixture} after --", f"-- {action}", fixture)
    for action in ("fill", "approve", "reject")
    for fixture in ("secret", "ssh", "expiry", "capability", "empty-pass")
)
CASES["credential-store"].extend(
    (f"{action} from {name} with {fixture}", f"{option} -- {action}", fixture)
    for action in ("get", "erase", "store")
    for name, option in (("seeded file", "--file seeded"), ("new file", "--fi=new"))
    for fixture in ("secret", "host", "ssh")
)
CASES["credential-store"].append(
    ("erase from seeded file with the stored password", "--file seeded erase", "seeded-password")
)
CASES["credential-cache"].extend(
    (f"{action} without daemon, timeout {timeout}",
     f"--timeout={timeout} --socket {{case}}/absent/cache -- {action}", "request")
    for action in ("get", "erase", "exit")
    for timeout in ("0", "1", "300", "-1")
)
CASES["credential-cache"].extend([
    ("live erase with a different password", "--socket={socket} erase", "seeded-password"),
    ("live erase with a different token", "--socket={socket} erase", "token-other"),
    ("live erase with the cached token", "--socket={socket} erase", "token"),
])
CASES["credential-cache--daemon"].extend([
    ("empty socket operand", "{empty_arg}", ""),
    ("absolute socket after --debug --", "--debug -- {listen}", ""),
    ("non socket path option argument", "--debug --help", ""),
    ("debug flag unset before extra operand", "--no-debug relative extra", ""),
    ("option-looking relative socket with an extra operand", "-- --debug extra", ""),
])
CASES["http-fetch"].extend(
    (f"{name} with {target_name}", f"{options} {target} {{url}}", "")
    for name, options in (("all plus verbose", "-a -v"), ("commit then tree", "-c -t"),
                          ("recovery and all", "--recover -a"), ("write a ref", "-w heads/manual"))
    for target_name, target in (("tip", "{oid}"), ("parent", "{parent}"), ("branch", "refs/heads/main"))
)
CASES["http-fetch"].extend([
    ("multiple stdin refs with recovery", "--stdin --recover {url}", "oids"),
    ("multiple stdin refs with all", "-a --stdin {url}", "oids"),
    ("multiple stdin refs with verbose", "-v --stdin {url}", "oids"),
    ("end of options before stdin URL", "--stdin -- {url}", "oids"),
])
CASES["http-backend"].extend(
    (f"{method} {resource} through CGI PATH_INFO", "", f"cgi-resource:{method}:{path}")
    for method in ("GET", "HEAD")
    for resource, path in (("packs", "/repo/objects/info/packs"), ("missing plain file", "/repo/missing"),
                           ("bare HEAD", "/repo/HEAD"), ("linked HEAD", "/linked/HEAD"))
)

# Cover the same synopsis from different argument and request boundaries.
CASES["credential"].extend(
    (f"{action} with {fixture} record", action, fixture)
    for action in ("fill", "approve", "reject")
    for fixture in ("request", "host", "protocol", "blank", "duplicate-user", "skip-field", "crlf")
)
CASES["credential-store"].extend(
    (f"{action} using {name}", f"{option} {action}", "secret")
    for action in ("get", "erase", "store")
    for name, option in (
        ("prefix assignment", "--f=seeded"),
        ("relative path with dot", "--file ./seeded"),
        ("absolute path", "--file={case}/seeded"),
        ("second existing file", "--file new --file seeded"),
        ("second missing file", "--file seeded --file=new"),
    )
)
CASES["credential-cache"].extend(
    (f"{action} with timeout argument {timeout}",
     f"--timeout {timeout} --socket {{case}}/absent/socket {action}", "request")
    for action in ("get", "erase", "exit")
    for timeout in ("+1", "00", "0002", "2147483647", "seconds", "1.5")
)
CASES["credential-cache--daemon"].extend(
    (f"{label}: {socket_name}", f"{flags} {socket}".strip(), "")
    for label, flags in (
        ("positional socket", ""),
        ("debug socket", "--debug"),
        ("abbreviated debug socket", "--de"),
        ("negative debug socket", "--no-debug"),
        ("overridden debug socket", "--debug --no-debug"),
        ("socket after option terminator", "--"),
    )
    for socket_name, socket in (
        ("relative name", "socket"),
        ("current directory", "."),
        ("explicitly relative path", "./socket"),
        ("nested relative path", "cache/socket"),
        ("UTF-8 directory", "日本語/socket"),
        ("parent-relative path", "../socket"),
        ("empty socket argument", "{empty_arg}"),
        ("option-looking socket name", "--socket-name"),
    )
)
CASES["http-fetch"].extend(
    (f"{name} from {label}", f"{flags} {target} {{url}}", "")
    for name, flags in (
        ("verbose tree", "-v -t"),
        ("verbose commit", "-v -c"),
        ("tree with recovery", "-t --recover"),
        ("commit with recovery", "-c --recover"),
        ("write tree to ref", "-t -w heads/tree"),
        ("write commit to ref", "-c -w heads/commit"),
    )
    for label, target in (("tip", "{oid}"), ("parent", "{parent}"), ("named branch", "refs/heads/main"))
)
CASES["http-backend"].extend(
    (f"{method} on {path}", "", f"cgi-resource:{method}:{path}")
    for method in ("GET", "HEAD")
    for path in (
        "/repo/info/refs", "/repo/objects/info/alternates", "/repo/objects/info/http-alternates",
        "/repo/objects/info/missing", "/repo/objects/not-an-object", "/empty/HEAD",
        "/empty/info/refs", "/empty/objects/info/packs",
    )
)
CASES["http-backend"].extend(
    (f"{method} discovery for {service} protocol {version}", "", f"cgi-discovery:{method}:{service}:{version}")
    for service in ("upload-pack", "receive-pack")
    for method in ("GET", "HEAD")
    for version in (0, 1, 2)
)
CASES["http-backend"].extend(
    (f"{method} on info/refs", "", f"cgi-resource:{method}:/repo/info/refs")
    for method in ("POST", "DELETE", "TRACE", "PATCH")
)

INPUTS = {
    "": b"", "blank": b"\n", "request": REQUEST, "secret": SECRET,
    "host": b"host=fixture.invalid\n\n", "protocol": b"protocol=https\n\n",
    "ssh": SECRET.replace(b"https", b"ssh").replace(b"username=", b"path=literal%20name\nusername="),
    "expiry": SECRET[:-1] + b"password_expiry_utc=123\n\n",
    "capability": SECRET[:-1] + b"capability[]=state\nstate[]=fixture\n\n",
    "malformed": b"protocol=https\ninvalid line\nhost=fixture.invalid\n",
    "empty-pass": SECRET.replace(b"fictional-pass", b""),
    "seeded-password": SECRET.replace(b"fictional-pass", b"fictional-old"),
    "duplicate-user": SECRET.replace(b"username=sample", b"username=other\nusername=sample"),
    "skip-field": SECRET.replace(b"host=", b"unknown=value\nhost="),
    "crlf": SECRET.replace(b"\n", b"\r\n"),
    "token": TOKEN, "token-other": TOKEN.replace(b"fixture-actual", b"fixture-other"),
}


class Static(http.server.SimpleHTTPRequestHandler):
    def log_message(self, *_):
        pass


def ref(git, env, cwd, *args, data=b""):
    return subprocess.run([git, *args], cwd=cwd, env=env, input=data,
                          capture_output=True, check=True, timeout=20).stdout


def snapshot(folder, root):
    result = {}
    for path in sorted(folder.rglob("*")):
        name = str(path.relative_to(folder))
        if path.parent.name == "pack" and path.name.startswith("tmp_pack_"):
            name = str(path.relative_to(folder).parent / "tmp_pack_<unique>")
        if path.is_symlink():
            result[name] = ("link", os.readlink(path))
        elif path.is_file():
            contents = path.read_bytes().replace(os.fsencode(root), b"<case>")
            result[name] = (stat.S_IMODE(path.stat().st_mode), contents)
        elif path.is_dir():
            result[name] = (stat.S_IMODE(path.stat().st_mode),)
    return result


def daemon_ready(binary, args, cwd, env, action):
    with subprocess.Popen([binary, *args], cwd=cwd, env=env, stdin=subprocess.DEVNULL,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE) as daemon:
        try:
            return action(daemon)
        finally:
            if daemon.poll() is None:
                daemon.terminate()
            try:
                daemon.wait(timeout=3)
            except subprocess.TimeoutExpired:
                daemon.kill()
                daemon.wait()


def normalize(data, *roots):
    for root in roots:
        data = data.replace(os.fsencode(root), b"<case>")
    return data


def run(binary, command, words, fixture, cwd, base, values, repo, origin):
    env = dict(base, HOME=str(cwd / "home"), XDG_CONFIG_HOME=str(cwd / "home/.config"),
               XDG_CACHE_HOME=str(cwd / "home/.cache"))
    (cwd / "home").mkdir(mode=0o700)
    if fixture == "fake-man":
        viewer = cwd / "man"
        viewer.write_text('#!/bin/sh\nprintf "%s\\n" "$@"\n')
        viewer.chmod(0o700)
        env["PATH"] = str(cwd) + os.pathsep + env["PATH"]
    if command == "http-fetch":
        shutil.copytree(repo, cwd / ".git")
    if command == "credential-store":
        seed = cwd / "seeded"
        seed.write_bytes(b"https://sample:fictional-old@fixture.invalid\nhttps://someone:fictional@other.invalid\n")
        seed.chmod(0o600)
    if command == "credential-cache--daemon":
        (cwd / "insecure").mkdir()
        (cwd / "insecure").chmod(0o755)

    prefix = ["-c", "http.maxRequests=1"] if command == "http-fetch" else []
    data = INPUTS.get(fixture, b"")
    if fixture == "oid":
        data = (values["oid"] + "\n").encode()
    elif fixture == "oids":
        data = (values["oid"] + "\theads/first\n" + values["parent"] + "\theads/second\n").encode()
    elif fixture.startswith("cgi"):
        env.update(REQUEST_METHOD="GET", GIT_PROJECT_ROOT=str(origin), PATH_INFO="/repo/info/refs",
                   GIT_HTTP_EXPORT_ALL="1", SERVER_PROTOCOL="HTTP/1.1")
        changes = {
            "cgi-head": {"PATH_INFO": "/repo/HEAD"},
            "cgi-head-method": {"REQUEST_METHOD": "HEAD"},
            "cgi-linked": {"PATH_INFO": "/linked/HEAD"},
            "cgi-put": {"REQUEST_METHOD": "PUT"},
            "cgi-missing": {"PATH_INFO": "/missing/info/refs"},
            "cgi-upload": {"QUERY_STRING": "service=git-upload-pack"},
            "cgi-v2": {"QUERY_STRING": "service=git-upload-pack", "HTTP_GIT_PROTOCOL": "version=2"},
            "cgi-receive": {"QUERY_STRING": "service=git-receive-pack"},
            "cgi-user": {"QUERY_STRING": "service=git-receive-pack", "REMOTE_USER": "fixture"},
            "cgi-no-upload": {"QUERY_STRING": "service=git-upload-pack"},
            "cgi-no-receive": {"QUERY_STRING": "service=git-receive-pack", "REMOTE_USER": "fixture"},
            "cgi-post": {"REQUEST_METHOD": "POST", "PATH_INFO": "/repo/git-upload-pack"},
            "cgi-gzip": {"REQUEST_METHOD": "POST", "PATH_INFO": "/repo/git-upload-pack",
                         "CONTENT_TYPE": "application/x-git-upload-pack-request",
                         "HTTP_CONTENT_ENCODING": "gzip", "HTTP_GIT_PROTOCOL": "version=2"},
            "cgi-unknown": {"QUERY_STRING": "service=git-fixture"},
        }
        env.update(changes.get(fixture, {}))
        if fixture.startswith("cgi-resource:"):
            _, method, resource = fixture.split(":", 2)
            env.update(REQUEST_METHOD=method, PATH_INFO=resource)
        elif fixture.startswith("cgi-discovery:"):
            _, method, service, version = fixture.split(":")
            env.update(REQUEST_METHOD=method, QUERY_STRING="service=git-" + service,
                       HTTP_GIT_PROTOCOL="version=" + version, REMOTE_USER="fixture")
        if fixture == "cgi-unexported":
            env.pop("GIT_HTTP_EXPORT_ALL")
        elif fixture == "cgi-translated":
            env.pop("GIT_PROJECT_ROOT")
            env["PATH_TRANSLATED"] = str(origin / "repo/HEAD")
        elif fixture == "cgi-gzip":
            capability = f"object-format={values['object_format']}\n".encode()
            packet = f"{len(capability) + 4:04x}".encode() + capability
            data = gzip.compress(b"0014command=ls-refs\n" + packet + b"00010000", mtime=0)
            env["CONTENT_LENGTH"] = str(len(data))
        setting = {"cgi-no-files": "http.getanyfile=false", "cgi-no-upload": "http.uploadpack=false",
                   "cgi-no-receive": "http.receivepack=false"}.get(fixture)
        if setting:
            prefix = ["-c", setting]

    args = [*prefix, command, *(word.format(**values, case=cwd, socket=cwd / "private/socket",
                                           listen=cwd / "private/socket", empty_arg="") for word in words.split())]

    def invoke(command_args, body=b""):
        process = subprocess.run([binary, *command_args], cwd=cwd, env=env,
                                 input=body, capture_output=True, timeout=12)
        return process.returncode, process.stdout, process.stderr

    def ready(daemon, sock):
        import select
        if not select.select([daemon.stdout], [], [], 8)[0]:
            raise RuntimeError("daemon readiness timed out")
        greeting = daemon.stdout.readline()
        if not greeting:
            return daemon.wait(timeout=3), greeting, daemon.stderr.read()
        if command == "credential-cache--daemon":
            invoke(["credential-cache", "--socket=" + str(sock), "exit"])
            code = daemon.wait(timeout=5)
            return code, greeting + daemon.stdout.read(), daemon.stderr.read()
        token = fixture in ("token", "token-other")
        if words.endswith((" get", " erase")):
            invoke(["credential-cache", "--socket=" + str(sock), "store"], TOKEN if token else SECRET)
        reply = invoke(args, data)
        if not words.endswith(" exit"):
            follow = invoke(["credential-cache", "--socket=" + str(sock), "get"],
                            TOKEN_CONTEXT + b"\n" if token else REQUEST)
            invoke(["credential-cache", "--socket=" + str(sock), "exit"])
            reply = (reply[0], reply[1] + b"\0" + follow[1], reply[2] + follow[2])
        daemon.wait(timeout=5)
        return reply

    if "{socket}" in words or "{listen}" in words:
        sock = cwd / "private/socket"
        start = args if command == "credential-cache--daemon" else ["credential-cache--daemon", str(sock)]
        result = daemon_ready(binary, start, cwd, env, functools.partial(ready, sock=sock))
    else:
        result = invoke(args, data)
    return result[0], normalize(result[1], cwd), normalize(result[2], cwd), snapshot(cwd, cwd)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("ngit", type=lambda value: str(Path(value).resolve()))
    parser.add_argument("--object-format", choices=("sha1", "sha256"), default="sha1")
    parser.add_argument("--match", default="", help="run case names containing this text")
    parser.add_argument("--details", action="store_true", help="show redacted differences")
    args = parser.parse_args()
    git = shutil.which("git")
    env = {k: v for k, v in os.environ.items()
           if not (k.startswith(("GIT_", "HTTP_", "XDG_")) or "proxy" in k.lower())}
    env.update(GIT_CONFIG_GLOBAL=os.devnull, GIT_CONFIG_NOSYSTEM="1", GIT_TERMINAL_PROMPT="0",
               GIT_AUTHOR_NAME="Fixture", GIT_COMMITTER_NAME="Fixture",
               GIT_AUTHOR_EMAIL="fixture@example.invalid", GIT_COMMITTER_EMAIL="fixture@example.invalid",
               GIT_AUTHOR_DATE="2001-01-01T00:00:00+00:00", GIT_COMMITTER_DATE="2001-01-01T00:00:00+00:00",
               GIT_CONFIG_COUNT="1", GIT_CONFIG_KEY_0="maintenance.auto", GIT_CONFIG_VALUE_0="false",
               LC_ALL="C", NGIT_NO_IMAGE="1", NO_PROXY="127.0.0.1")
    # Use the same fresh-directory entry point as the randomized comparisons.
    folder = subprocess.check_output(["sh", "-c", 'cd "$(mktemp -d)" || exit 1; pwd'], text=True).strip()
    with contextlib.ExitStack() as stack:
        stack.callback(shutil.rmtree, folder)
        root = Path(folder)
        env["HOME"] = str(root)
        format_arg = "--object-format=" + args.object_format
        ref(git, env, root, "init", "-qb", "main", "--template=", format_arg, "source")
        for label in ("first", "second"):
            (root / "source/file").write_text(label + "\n")
            if label == "second":
                (root / "source/日本語").write_text("another tree entry\n")
            ref(git, env, root / "source", "add", ".")
            ref(git, env, root / "source", "commit", "-qm", label)
        ref(git, env, root, "clone", "-q", "--bare", "--template=", "source", "repo")
        ref(git, env, root / "repo", "update-server-info")
        ref(git, env, root / "source", "worktree", "add", "-qb", "linked", str(root / "linked"))
        ref(git, env, root, "init", "-q", "--bare", "--template=", format_arg, "empty")
        oid = ref(git, env, root / "source", "rev-parse", "HEAD").decode().strip()
        parent = ref(git, env, root / "source", "rev-parse", "HEAD^").decode().strip()
        pack = ref(git, env, root / "source", "pack-objects", "--stdout", "--revs", data=(oid+"\n").encode())
        (root / "repo/bulk.pack").write_bytes(pack)
        server = stack.enter_context(http.server.ThreadingHTTPServer(
            ("127.0.0.1", 0), functools.partial(Static, directory=root)))
        thread = threading.Thread(target=server.serve_forever, kwargs={"poll_interval": .05})
        thread.start()
        stack.callback(thread.join)
        stack.callback(server.shutdown)
        hash_bytes = len(oid) // 2
        values = dict(oid=oid, parent=parent, pack=pack[-hash_bytes:].hex(),
                      object_format=args.object_format, null="0"*len(oid), url=f"http://127.0.0.1:{server.server_port}/repo")
        count = bad = 0
        for command, rows in CASES.items():
            for number, (label, words, fixture) in enumerate(rows, 1):
                title = f"{command} {number:02d} {label}"
                if args.match not in title:
                    continue
                count += 1
                left, right = root / f"{count}-git", root / f"{count}-ngit"
                left.mkdir()
                right.mkdir()
                a, b = [run(binary, command, words, fixture, directory, env, values,
                            root / "empty", root) for binary, directory in ((git, left), (args.ngit, right))]
                if a != b:
                    bad += 1
                    difference = ",".join(key for key, x, y in zip(("status", "stdout", "stderr", "files"), a, b) if x != y)
                    print(f"FAIL {title}: {difference} ({a[0]}/{b[0]})", flush=True)
                    if args.details:
                        for name, expected, actual in zip(("stdout", "stderr", "files"), a[1:], b[1:]):
                            if expected == actual:
                                continue
                            if name == "files":
                                for key in sorted(expected.keys() | actual.keys()):
                                    a_file, b_file = expected.get(key), actual.get(key)
                                    if a_file != b_file:
                                        def summary(item):
                                            if item is None:
                                                return "missing"
                                            if len(item) == 1:
                                                return f"{item[0]:o} directory"
                                            return f"{item[0]:o}, {len(item[1])} bytes"
                                        print(f"  {key}: {summary(a_file)} / {summary(b_file)}")
                            else:
                                clean = lambda data: re.sub(rb"(?i)((?:password|credential)=)[^\n]*", rb"\1[redacted]", data)
                                print(f"  {name}: {clean(expected)!r} / {clean(actual)!r}")

                else:
                    print(f"PASS {title}", flush=True)
        print(f"{count} hand cases, {bad} differences")
        return int(not count or bool(bad))


if __name__ == "__main__":
    raise SystemExit(main())
