"""Loopback-only HTTP transport tests and clone measurements."""

import gzip
import importlib.util
import contextlib
import os
from pathlib import Path
import random
import re
import resource
import select
import socket
import shlex
import socketserver
import subprocess
import sys
import tempfile
import threading
import time


ROOT = Path(__file__).resolve().parents[1]
SPEC = importlib.util.spec_from_file_location("smart_http_fixture", ROOT / "test/smart-http-fixture.py")
FIXTURE = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(FIXTURE)
NGIT = shlex.split(os.environ.get("NGIT_COMPAT_COMMAND", str(ROOT / "bin/ngit")))
ENV = {key: value for key, value in os.environ.items()
       if not key.lower().endswith("_proxy") and not key.startswith("GIT_")}
ENV.update(LC_ALL="C", GIT_CONFIG_NOSYSTEM="1", GIT_CONFIG_GLOBAL=os.devnull,
           GIT_TERMINAL_PROMPT="0", GIT_AUTHOR_NAME="HTTP Fixture",
           GIT_AUTHOR_EMAIL="fixture@example.test", GIT_COMMITTER_NAME="HTTP Fixture",
           GIT_COMMITTER_EMAIL="fixture@example.test")


def run(program, *args, cwd=None, env=None, timeout=45):
    return subprocess.run([*program, *args], cwd=cwd, env=ENV | (env or {}),
                          capture_output=True, timeout=timeout)


def checked(program, *args, **kwargs):
    result = run(program, *args, **kwargs)
    if result.returncode:
        raise AssertionError((program, args, result.returncode, result.stderr))
    return result.stdout


def make_repo(root, size):
    repo = root / "repo.git"
    checked(["git"], "init", "--quiet", "-b", "main", str(repo))
    (repo / "data").write_bytes(random.Random(2473).randbytes(size))
    checked(["git"], "add", "data", cwd=repo)
    checked(["git"], "commit", "--quiet", "-m", "fixture", cwd=repo)
    return checked(["git"], "ls-remote", str(repo))


def measure(root):
    make_repo(root, 20 * 1024 * 1024)
    for tls in (False, True):
        timings, peaks = [], []
        with FIXTURE.SmartHTTPServer(root, tls=tls, forward_protocol=True) as server:
            args = ("-c", "http.sslCAInfo=" + server.ca_file) if tls else ()
            for i in range(3):
                checkout = root / f"checkout-{tls}-{i}"
                stats = checked([sys.executable, __file__, "--measure-child", *NGIT],
                                *args, "clone", "-q", server.url("repo.git"), str(checkout))
                ms, peak = map(int, stats.split())
                timings.append(ms)
                peaks.append(peak)
                checked(["git"], "fsck", "--strict", cwd=checkout)
        print(f"{'HTTPS' if tls else 'HTTP'}: ms={timings}, peak_KiB={peaks}", flush=True)


def refs(url, expected, *options, env=None):
    args = (*options, "ls-remote", url)
    assert checked(["git"], *args, env=env) == expected
    assert checked(NGIT, *args, env=env) == expected


def failed(url, *options, env=None, git_fails=True, same_message=False):
    args = (*options, "ls-remote", url)
    ngit = run(NGIT, *args, env=env)
    if git_fails:
        git = run(["git"], *args, env=env)
        assert git.returncode == ngit.returncode == 128, (git, ngit)
        if same_message:
            assert git.stderr == ngit.stderr, (git, ngit)
    else:
        assert ngit.returncode == 128, ngit
    assert not ngit.stdout and b"fatal:" in ngit.stderr, ngit
    assert not re.search(rb"void-function|wrong-type-argument|backtrace|panicked", ngit.stderr), ngit
    return ngit.stderr


@contextlib.contextmanager
def raw_server(reply, pause=0):
    class Handler(socketserver.StreamRequestHandler):
        def handle(self):
            self.connection.settimeout(5)
            while self.rfile.readline() not in (b"\r\n", b""):
                pass
            try:
                if pause:
                    time.sleep(pause)
                if callable(reply):
                    reply(self.wfile)
                else:
                    self.wfile.write(reply)
            except (BrokenPipeError, ConnectionResetError):
                pass

    with socketserver.ThreadingTCPServer(("127.0.0.1", 0), Handler) as server:
        server.daemon_threads = True
        thread = threading.Thread(target=server.serve_forever, kwargs={"poll_interval": 0.02})
        thread.start()
        try:
            yield f"http://127.0.0.1:{server.server_address[1]}/repo.git"
        finally:
            server.shutdown()
            thread.join()


def test_framing(expected):
    oid = expected.split(None, 1)[0]
    def packet(body):
        return f"{len(body) + 4:04x}".encode() + body

    advert = (packet(b"# service=git-upload-pack\n") + b"0000" + packet(oid + b" HEAD") +
              packet(oid + b" refs/heads/main\n") + b"0000")
    head = b"HTTP/1.1 200 OK\r\nContent-Type: application/x-git-upload-pack-advertisement\r\n"
    sized = head + f"Content-Length: {len(advert)}\r\n\r\n".encode()
    chunks = head + b"Transfer-Encoding: chunked\r\n\r\n"
    encoded = gzip.compress(advert, mtime=0)
    gzip_head = head + b"Content-Encoding: gzip\r\nTransfer-Encoding: chunked\r\n\r\n"
    with raw_server(gzip_head + f"{len(encoded):x}\r\n".encode() + encoded + b"\r\n0\r\n\r\n") as url:
        refs(url, expected, "-c", "protocol.version=0")
    members = gzip.compress(advert[:23], mtime=0) + gzip.compress(advert[23:], mtime=0)
    with raw_server(gzip_head + f"{len(members):x}\r\n".encode() + members + b"\r\n0\r\n\r\n") as url:
        assert checked(NGIT, "-c", "protocol.version=0", "ls-remote", url) == expected
    for damaged in (encoded[:-1], encoded[:-8] + bytes([encoded[-8] ^ 1]) + encoded[-7:]):
        with raw_server(gzip_head + f"{len(damaged):x}\r\n".encode() + damaged + b"\r\n0\r\n\r\n") as url:
            failed(url, "-c", "protocol.version=0", git_fails=False)
    with raw_server(sized[:-2] + f"Content-Length: {len(advert)}\r\n\r\n".encode() + advert) as url:
        refs(url, expected, "-c", "protocol.version=0")
    for name, reply, compare in (
        ("empty connection", b"", True),
        ("cut status", b"HTTP/1.1 20", True),
        ("cut header", head, True),
        ("cut sized body", sized + advert[:-1], True),
        ("cut chunk", chunks + b"A\r\n12", True),
        ("cut chunk trailer", chunks + b"0\r\n", False),
        ("invalid header", head + b" Bad: fold\r\n\r\n" + advert, False),
        ("bare CR", head + b"X-Bad: first\rsecond\r\n\r\n" + advert, False),
        ("NUL header", head + b"X-Bad: first\x00second\r\n\r\n" + advert, False),
        ("conflicting lengths", sized[:-2] + b"Content-Length: 0\r\n\r\n" + advert, False),
        ("extra bytes after close-framed response", sized[:-2] + b"Connection: close\r\n\r\n" +
         advert + b"extra", False),
        ("ambiguous framing", sized[:-2] + b"Transfer-Encoding: chunked\r\n\r\n0\r\n\r\n", False),
        ("invalid chunk size", chunks + b"xyz\r\n", True),
        ("overflowing chunk size", chunks + b"10000000000000000\r\n", False),
        ("signed overflow in chunk size", chunks + b"ffffffffffffffff\r\n", False),
    ):
        with raw_server(reply) as url:
            try:
                failed(url, "-c", "protocol.version=0", git_fails=compare,
                       same_message=name in ("empty connection", "cut status", "cut sized body"))
            except AssertionError as err:
                raise AssertionError(name, err) from err
    def excessive_headers(stream):
        stream.write(head)
        line = b"X-Fill: " + b"a" * 1014 + b"\r\n"
        for _ in range(100 * 1024):
            stream.write(line)

    with raw_server(excessive_headers) as url:
        result = run(NGIT, "ls-remote", url, timeout=5)
        assert result.returncode == 128 and b"excessive response" in result.stderr, result
    with raw_server(sized + advert, pause=2.5) as url:
        failed(url, "-c", "protocol.version=0", "-c", "http.lowSpeedLimit=10",
               "-c", "http.lowSpeedTime=1", same_message=True)
    print("PASS gzip response, framing failures, and low-speed timeout", flush=True)


def test_tls(root, expected):
    with FIXTURE.SmartHTTPServer(root, keep_alive=True) as server:
        url = server.url("repo.git")
        args = ("-c", "http.sslCAInfo=" + server.ca_file)
        refs(url, expected, *args)
        failed(url)
        failed(url.replace("localhost", "127.0.0.1"), *args)
        capath = root / "ca-directory"
        capath.mkdir()
        (capath / "ca.pem").write_bytes(Path(server.ca_file).read_bytes())
        checked(["openssl"], "rehash", str(capath))
        refs(url, expected, "-c", "http.sslCAPath=" + str(capath))
        refs(url, expected, "-c", "http.sslVerify=false")
        refs(url, expected, env={"GIT_SSL_NO_VERIFY": "1"})
    with FIXTURE.SmartHTTPServer(root, certificate=identity(root, "ip", "IP:127.0.0.1")) as server:
        url = server.url("repo.git")
        args = ("-c", "http.sslCAInfo=" + server.ca_file)
        failed(url, *args)
        refs(url.replace("localhost", "127.0.0.1"), expected, *args)
    key, req, cert = (str(root / name) for name in ("key.pem", "req.pem", "expired.pem"))
    checked(["openssl"], "req", "-new", "-newkey", "rsa:2048", "-nodes",
            "-keyout", key, "-out", req, "-subj", "/CN=localhost",
            "-addext", "subjectAltName=DNS:localhost")
    checked(["openssl"], "x509", "-req", "-in", req, "-signkey", key, "-out", cert,
            "-not_before", "20000101000000Z", "-not_after", "20010101000000Z",
            "-copy_extensions", "copy")
    with FIXTURE.SmartHTTPServer(root, certificate=(cert, key)) as server:
        failed(server.url("repo.git"), "-c", "http.sslCAInfo=" + cert)
    client_cert = str(root / "client.pem")
    checked(["openssl"], "x509", "-req", "-in", req, "-signkey", key, "-out", client_cert,
            "-days", "1")
    with FIXTURE.SmartHTTPServer(root, client_ca=client_cert) as server:
        url = server.url("repo.git")
        ca = "http.sslCAInfo=" + server.ca_file
        failed(url, "-c", ca)
        refs(url, expected, "-c", ca, "-c", "http.sslCert=" + client_cert, "-c", "http.sslKey=" + key)
    print("PASS TLS trust, hostname, explicit override, expiry, and client identity", flush=True)


def identity(root, name, san):
    cert, key = (str(root / f"{name}.{extension}.pem") for extension in ("cert", "key"))
    checked(["openssl"], "req", "-x509", "-newkey", "rsa:2048", "-nodes", "-days", "1",
            "-keyout", key, "-out", cert, "-subj", f"/CN={san.split(':', 1)[1]}",
            "-addext", "subjectAltName=" + san)
    return cert, key


def test_bearer(root, expected):
    token = "test-bearer-credential"
    helper, operations = root / "helper", root / "operations"
    helper.write_text(f'''#!/bin/sh
line=$(cat)
printf '%s\\n' "$1" >> {shlex.quote(str(operations))}
if [ "$1" = get ] && printf '%s\\n' "$line" | grep -Fxq 'capability[]=authtype'; then
    printf '%s\\n' 'capability[]=authtype' 'authtype=Bearer' 'credential={token}'
fi
''')
    helper.chmod(0o700)
    def challenge(request, code, headers, response):
        if request.headers.get("Authorization") != "Bearer " + token:
            return 401, {"WWW-Authenticate": 'Bearer realm="fixture"'}, b""
        return code, headers, response

    with FIXTURE.SmartHTTPServer(root, tls=False, rewrite_response=challenge,
                                 keep_alive=True) as server:
        url = server.url("repo.git")
        args = ("-c", "credential.helper=" + str(helper), "ls-remote", url)
        result = run(NGIT, *args, env={"GIT_TRACE_CURL": "1"})
        assert result.returncode == 0 and result.stdout == expected, result
        assert token.encode() not in result.stderr, result.stderr
        assert operations.read_text().splitlines() == ["get", "store"]
        assert server.requests[-1][2].get("Authorization") == "Bearer " + token
        operations.unlink()
        server.rewrite_response = lambda *_: (401, {"WWW-Authenticate": "Bearer"}, b"")
        failed(url, "-c", "credential.helper=" + str(helper), git_fails=False)
        assert operations.read_text().splitlines() == ["get", "erase"]
    print("PASS Bearer helper, approval, and trace redaction", flush=True)


def test_redirect(root):
    suffix = "/repo.git/info/refs?service=git-upload-pack"
    with FIXTURE.SmartHTTPServer(root, tls=False) as target:
        location = target.url("repo.git/info/refs?service=git-upload-pack")
        with FIXTURE.SmartHTTPServer(root, routes={suffix: (302, {"Location": location}, b"")}) as origin:
            args = ("-c", "http.sslCAInfo=" + origin.ca_file)
            url = origin.url("repo.git")
            off = (*args, "-c", "http.followRedirects=false", "ls-remote", url)
            git, ngit = run(["git"], *off), run(NGIT, *off)
            assert (git.returncode, git.stderr) == (ngit.returncode, ngit.stderr) and git.returncode == 128
            failed(url, *args, git_fails=False)
            assert not target.requests
    print("PASS disabled redirects and TLS downgrade isolation", flush=True)


def test_redirect_secrets(root, expected):
    suffix = "/repo.git/info/refs?service=git-upload-pack"
    credential = root / "fixture-credentials"
    store = str(Path(checked(["git"], "--exec-path").decode().strip()) / "git-credential-store")
    with FIXTURE.SmartHTTPServer(root, certificate=identity(root, "redirect", "IP:127.0.0.1")) as target:
        location = target.url(suffix.lstrip("/")).replace("localhost", "127.0.0.1")
        routes = {suffix: (302, {"Location": location}, b"")}
        with FIXTURE.SmartHTTPServer(root, auth="redirect:only-origin", routes=routes) as origin:
            url = origin.url("repo.git")
            credential.write_text(origin.url().replace("https://", "https://redirect:only-origin@") + "\n")
            credential.chmod(0o600)
            bundle = root / "redirect-ca.pem"
            bundle.write_bytes(Path(origin.ca_file).read_bytes() + Path(target.ca_file).read_bytes())
            result = checked(NGIT, "-c", "http.sslCAInfo=" + str(bundle), "-c",
                             "credential.helper=" + shlex.join([store, "--file=" + str(credential)]),
                             "-c", "http.extraHeader=X-Private: test-secret", "ls-remote", url)
            assert result == expected
            assert any(request[2].get("Authorization") for request in origin.requests)
            assert all(request[2].get("X-Private") == "test-secret" for request in origin.requests)
            assert target.requests and not any(
                name.lower() in {"x-private", "authorization"}
                for request in target.requests for name in request[2])
    print("PASS cross-host redirect strips extra headers and stored credentials", flush=True)


def test_proxy(root, expected):
    connects = []
    wrong_identity = identity(root, "wrong-proxy", "DNS:other.invalid")
    with (FIXTURE.SmartHTTPServer(root, keep_alive=True) as origin,
          FIXTURE.SmartHTTPServer(root, certificate=wrong_identity) as wrong):
        upstream_port = origin.server.server_port
        class ProxyHandler(socketserver.StreamRequestHandler):
            def handle(self):
                self.connection.settimeout(5)
                request = self.rfile.readline().split()
                headers = {}
                while True:
                    line = self.rfile.readline()
                    if line in (b"\r\n", b""):
                        break
                    name, _, value = line.partition(b":")
                    headers[name.lower()] = value.strip()
                connects.append((request, headers))
                if headers.get(b"proxy-authorization") != b"Basic YWxpY2U6cHJveHk=":
                    self.wfile.write(b"HTTP/1.1 407 Proxy Authentication Required\r\n"
                                     b'Proxy-Authenticate: Basic realm="fixture"\r\n'
                                     b"Content-Length: 0\r\nConnection: close\r\n\r\n")
                    return
                assert request[:2] == [b"CONNECT", f"localhost:{origin.server.server_port}".encode()]
                with socket.create_connection(("127.0.0.1", upstream_port), timeout=5) as upstream:
                    self.wfile.write(b"HTTP/1.1 200 Connection established\r\n\r\n")
                    peers = {self.connection: upstream, upstream: self.connection}
                    try:
                        while readable := select.select(peers, [], [], 5)[0]:
                            for source in readable:
                                block = source.recv(65536)
                                if not block:
                                    return
                                peers[source].sendall(block)
                    except (BrokenPipeError, ConnectionResetError):
                        pass

        with socketserver.ThreadingTCPServer(("127.0.0.1", 0), ProxyHandler) as proxy:
            proxy.daemon_threads = True
            thread = threading.Thread(target=proxy.serve_forever, kwargs={"poll_interval": 0.02})
            thread.start()
            try:
                url = origin.url("repo.git")
                ca = "http.sslCAInfo=" + origin.ca_file
                env = {"https_proxy": f"http://alice:proxy@127.0.0.1:{proxy.server_address[1]}"}
                refs(url, expected, "-c", ca, env=env)
                assert connects and "Proxy-Authorization" not in origin.requests[-1][2]
                before = len(connects)
                refs(url, expected, "-c", ca, env=env | {"no_proxy": "localhost"})
                assert len(connects) == before
                bundle = root / "proxy-ca.pem"
                bundle.write_bytes(Path(origin.ca_file).read_bytes() + Path(wrong.ca_file).read_bytes())
                upstream_port = wrong.server.server_port
                failed(url, "-c", "http.sslCAInfo=" + str(bundle), env=env)
                assert len(connects) > before and not wrong.requests
            finally:
                proxy.shutdown()
                thread.join()
    print("PASS authenticated CONNECT, no_proxy, and misdirected tunnel rejection", flush=True)


def test_chunked_push(root):
    checked(["git"], "config", "http.receivepack", "true", cwd=root / "repo.git")
    checked(["git"], "checkout", "--detach", cwd=root / "repo.git")
    source = root / "checkout"
    (source / "new-data").write_bytes(random.Random(111).randbytes(180000))
    checked(["git"], "add", "new-data", cwd=source)
    checked(["git"], "commit", "-qm", "large push", cwd=source)
    with FIXTURE.SmartHTTPServer(root, tls=False, keep_alive=True) as server:
        checked(NGIT, "-c", "http.postBuffer=65520", "-c", "http.extraHeader=Expect: 100-continue",
                "push", "-q", server.url("repo.git"), "HEAD:refs/heads/chunked", cwd=source)
        posts = [request for request in server.requests if request[0] == "POST" and len(request[3]) > 65520]
        assert len(posts) == 1, len(posts)
        assert posts[0][2].get("Transfer-Encoding") == "chunked" and len(posts[0][3]) > 65520
        assert posts[0][2].get("Expect") == "100-continue"
        checked(["git"], "fsck", "--strict", cwd=root / "repo.git")
    print("PASS chunked upload with Expect: 100-continue", flush=True)


def test_gzip_request(root):
    repo = root / "repo.git"
    tree = checked(["git"], "rev-parse", "HEAD^{tree}", cwd=repo).decode().strip()
    for i in range(30):
        oid = checked(["git"], "commit-tree", tree, "-m", f"independent {i}", cwd=repo).decode().strip()
        checked(["git"], "update-ref", f"refs/heads/independent-{i}", oid, cwd=repo)
    compressed_responses = []
    def compress_response(request, code, headers, response):
        if request.command == "POST" and code == 200:
            assert request.headers.get("Accept-Encoding") == "gzip"
            encoded = gzip.compress(response, mtime=0)
            compressed_responses.append(len(encoded))
            return code, headers | {"Content-Encoding": "gzip"}, encoded
        return code, headers, response

    with FIXTURE.SmartHTTPServer(root, tls=False, keep_alive=True, forward_protocol=True,
                                 rewrite_response=compress_response) as server:
        checkout = root / "gzip-clone"
        url = server.url("repo.git")
        scope = url + ".userAgent"
        checked(NGIT, "-c", "protocol.version=2", "-c", "http.userAgent=unmatched",
                "-c", "http." + scope + "=scoped-agent", "clone", "-q", url, str(checkout))
        assert all(request[2].get("User-Agent") == "scoped-agent" for request in server.requests)
        assert any(request[2].get("Content-Encoding") == "gzip" and
                   len(gzip.decompress(request[3])) > 1024 for request in server.requests)
        assert max(compressed_responses) > 65536
        checked(["git"], "fsck", "--strict", cwd=checkout)
    print("PASS gzip negotiation upload and URL-scoped user agent", flush=True)


def test(root):
    expected = make_repo(root, 4096)
    with FIXTURE.SmartHTTPServer(root, tls=False, keep_alive=True, forward_protocol=True,
                                 chunked=True) as server:
        url = server.url("repo.git")
        checkout = root / "checkout"
        checked(NGIT, "clone", "-q", url, str(checkout))
        assert len(server.clients) > 1 and len(set(server.clients)) == 1, server.clients
        checked(["git"], "fsck", "--strict", cwd=checkout)
    try:
        with socket.socket(socket.AF_INET6) as probe:
            probe.bind(("::1", 0))
    except OSError as err:
        print(f"SKIP IPv6 loopback ({err})", flush=True)
    else:
        with FIXTURE.SmartHTTPServer(root, tls=False, hostname="[::1]",
                                     family=socket.AF_INET6) as server:
            refs(server.url("repo.git"), expected)
    print("PASS keep-alive clone and HTTP address handling", flush=True)
    def service_preamble(request, code, headers, response):
        if request.command == "GET":
            response = b"001e# service=git-upload-pack\n0000" + response
        return code, headers, response

    with FIXTURE.SmartHTTPServer(root, tls=False, forward_protocol=True,
                                 rewrite_response=service_preamble) as server:
        refs(server.url("repo.git"), expected, "-c", "protocol.version=2")
    print("PASS protocol v2 behind a service preamble", flush=True)
    test_tls(root, expected)
    test_framing(expected)
    test_bearer(root, expected)
    test_redirect(root)
    test_redirect_secrets(root, expected)
    test_proxy(root, expected)
    test_chunked_push(root)
    test_gzip_request(root)


def test_without_codecs(root):
    expected = make_repo(root, 1024)
    with FIXTURE.SmartHTTPServer(root, tls=False) as server:
        result = checked(NGIT, "-c", "protocol.version=0", "ls-remote", server.url("repo.git"),
                         env={"NGIT_TEST_MISSING_LIBZ": "1"})
        assert result == expected
        assert server.requests[0][2].get("Accept-Encoding") is None
        suffix = "/repo.git/info/refs?service=git-upload-pack"
        server.routes[suffix] = (200, {"Content-Encoding": "gzip", "Content-Type":
                                         "application/x-git-upload-pack-advertisement"}, gzip.compress(b""))
        stderr = failed(server.url("repo.git"), "-c", "protocol.version=0", git_fails=False,
                        env={"NGIT_TEST_MISSING_LIBZ": "1"})
        assert b"no available decoder" in stderr, stderr
    print("PASS plain HTTP when zlib and compiled codecs are unavailable", flush=True)


def main():
    if sys.argv[1:2] == ["--measure-child"]:
        start = time.monotonic()
        checked(sys.argv[2:])
        print(round((time.monotonic() - start) * 1000),
              resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss)
        return
    with tempfile.TemporaryDirectory(prefix="ngit-http-transport-") as directory:
        root = Path(directory)
        if sys.argv[1:] == ["--measure"]:
            measure(root)
        elif sys.argv[1:] == ["--empty-codec-cache"]:
            cache = root / "empty-cache"
            cache.mkdir()
            ENV.update(NGIT_NATIVE_CODEC_CACHE_DIR=str(cache),
                       NGIT_NELISP_COMPILER_ROOT=str(root / "absent-compiler"),
                       EMACS=str(root / "absent-emacs"))
            test(root / "libz")
            test_without_codecs(root / "plain")
            assert not list(cache.iterdir()), "HTTP populated the codec cache"
        else:
            test(root)


if __name__ == "__main__":
    main()
