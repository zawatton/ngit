#!/usr/bin/env python3
"""Bounded routing, repository boundaries, and real ngit/Git comparisons.

Run with routing, boundaries, e2e, or all (default). No persistent fixtures.
"""
import base64
import concurrent.futures
import json
import os
from pathlib import Path
import runpy
import shutil
import signal
import socket
import subprocess
import sys
import tempfile
import time
import unittest
from unittest import mock

ROOT = Path(__file__).resolve().parents[1]
DISPATCH = ROOT / "bin/ngit-git"
API = runpy.run_path(str(DISPATCH))
GIT = shutil.which("git")
MAGIT = ["--no-pager", "--literal-pathspecs", "-c", "core.preloadindex=true",
         "-c", "log.showSignature=false", "-c", "color.ui=false", "-c", "color.diff=false"]
MODE = sys.argv.pop(1) if len(sys.argv) > 1 else "all"


def run(command, cwd, env, data=b""):
    process = subprocess.Popen(command, cwd=cwd, env=env, stdin=subprocess.PIPE,
                               stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                               start_new_session=True)
    try:
        out, err = process.communicate(data, timeout=40)
    except subprocess.TimeoutExpired:
        os.killpg(process.pid, signal.SIGKILL)
        process.communicate()
        raise
    return process.returncode, out, err, process.pid


class Fixture(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory(prefix="ngit-dispatch-")
        self.addCleanup(self.temp.cleanup)
        self.base = Path(self.temp.name)
        self.repo = self.base / "repo"
        self.repo.mkdir()
        self.env = {k: v for k, v in os.environ.items()
                    if not k.startswith(("GIT_", "NGIT_"))}
        self.env.update(HOME=str(self.base), XDG_CONFIG_HOME=str(self.base / "xdg"),
                        GIT_CONFIG_NOSYSTEM="1", GIT_CONFIG_GLOBAL=os.devnull,
                        GIT_AUTHOR_DATE="2001-01-01T00:00:00+0000",
                        GIT_COMMITTER_DATE="2001-01-01T00:00:00+0000",
                        LC_ALL="C", NGIT_REAL_GIT=GIT,
                        NGIT_GIT_TRACE=str(self.base / "trace"))
        self.git("init", "-q", "--object-format=sha1")
        self.git("config", "user.name", "Dispatch Test")
        self.git("config", "user.email", "dispatch@example.invalid")
        (self.repo / "file").write_text("one\n")
        self.git("add", "file")
        self.git("commit", "-qm", "initial")

    def git(self, *args):
        result = run([GIT, *args], self.repo, self.env)
        self.assertEqual(result[0], 0, result[2])
        return result[1]

    def dispatch(self, args, env=None, data=b""):
        return run([str(DISPATCH), *args], self.repo, env or self.env, data)

    def backend(self):
        return json.loads((self.base / "trace").read_text().splitlines()[-1])["backend"]

    def fake(self):
        script = '''#!/usr/bin/env python3
import base64,json,os,subprocess,sys
a=sys.argv[1:]; tail=a[:]
while tail and tail[0].startswith('-'):
 if tail[0] in ('-C','-c'): tail=tail[2:]
 else: tail=tail[1:]
probes=[['config','--null','--list'],['ls-files','--stage','-v','-z'],['ls-files','--debug','-z'],['ls-files','--eol','--cached','--others','--exclude-standard','-z'],['for-each-ref','--count=1','--format=%(refname)','refs/replace'],['var','GIT_ATTR_SYSTEM'],['var','GIT_ATTR_GLOBAL']]
if os.path.basename(sys.argv[0])=='git-fake' and (tail in probes or tail[:2]==['rev-parse','--path-format=absolute']):
 os.execvpe(os.environ['TEST_REAL_GIT'],[os.environ['TEST_REAL_GIT'],*a],os.environ)
record={'args':a,'stdin':base64.b64encode(sys.stdin.buffer.read()).decode(),'pid':os.getpid(),'backend':os.path.basename(sys.argv[0])}
with open(os.environ['TEST_RECORD'],'a') as f: f.write(json.dumps(record)+'\\n')
sys.exit(int(os.environ.get('TEST_EXIT','0')))
'''
        for name in ("git-fake", "ngit-fake"):
            path = self.base / name
            path.write_text(script)
            path.chmod(0o755)
        self.env.update(NGIT_REAL_GIT=str(self.base / "git-fake"),
                        NGIT_COMMAND=str(self.base / "ngit-fake"),
                        TEST_REAL_GIT=GIT, TEST_RECORD=str(self.base / "record"))


@unittest.skipUnless(MODE in ("all", "routing"), "mode")
class Routing(Fixture):
    def test_supported_grammar(self):
        cases = [["status"], ["status", "--short"], ["status", "--porcelain"],
                 ["status", "--untracked-files=no"], ["diff"], ["diff", "--cached"],
                 ["diff", "--stat", "--", "file"], ["add", "file"], ["add", "-u"],
                 ["add", "-A", "--", "file"], ["commit", "-m", "-S secret"],
                 ["commit", "-F", "message.txt"], ["commit", "--amend", "-m", "message"],
                 ["switch", "-c", "topic"], ["log", "--oneline", "-5"],
                 ["log", "-n", "2"], ["config", "--get", "user.name"],
                 ["rev-parse", "--show-toplevel"], ["rev-parse", "--is-inside-work-tree"],
                 ["symbolic-ref", "--short", "HEAD"], ["cat-file", "-p", "HEAD"]]
        for args in cases:
            with self.subTest(args=args):
                self.assertIsNotNone(API["grammar"](args))

    def test_unsupported_grammar(self):
        cases = [["--version"], ["help"], ["st"], ["rebase", "-i"],
                 ["status", "-z"], ["status", "--branch"], ["status", "--unknown"],
                 ["add", "-p"], ["add", "-f", "file"], ["add", "--force", "file"],
                 ["commit", "-S", "-m", "x"], ["commit"],
                 ["commit", "-m"], ["commit", "-m", "x", "-F", "file"],
                 ["commit", "-F", "-"], ["commit", "-F", "~message"], ["-C", "~repo", "status"],
                 ["switch", "main"], ["switch", "--detach"], ["switch", "a", "b"], ["log", "--format=%H"],
                 ["config", "--get-all", "user.name"], ["for-each-ref"],
                 ["rev-parse", "--git-dir"], ["symbolic-ref", "HEAD", "refs/heads/x"],
                 ["rev-parse", "HEAD"], ["rev-parse", "--verify", "HEAD"],
                 ["cat-file", "-p", "HEAD..HEAD"], ["switch", "foo//bar"], ["switch", "foo/"],
                 ["cat-file", "--batch"], ["diff", "file"], ["--bare", "status"],
                 ["--git-dir=.git", "status"], ["--work-tree=.", "status"],
                 ["-c", "alias.st=status", "status"], ["-c", "core.fsmonitor=true", "status"],
                 ["-C"], ["add", "--", ":(literal)file"], ["add", "--", "*.txt"]]
        for args in cases:
            with self.subTest(args=args):
                self.assertIsNone(API["grammar"](args))

    def test_exec_exact_once_and_stdin(self):
        self.fake()
        for args, backend in ((["status", "--short"], "ngit"),
                              (["-c", "user.name=Other", "-C", ".", "-C", "", "status", "--short"], "ngit"),
                              (["add", "-p", "--", "space file"], "git"),
                              ([*MAGIT, "diff", "--", "file"], "ngit"),
                              ([*MAGIT, "diff", "--", "*.txt"], "git")):
            with self.subTest(args=args):
                record = self.base / "record"
                record.unlink(missing_ok=True)
                self.env["TEST_EXIT"] = "37"
                result = self.dispatch(args, data=b"binary\x00input\n")
                self.assertEqual(result[0], 37)
                records = [json.loads(x) for x in record.read_text().splitlines()]
                self.assertEqual(len(records), 1)
                expected = [x for x in args if x != "--literal-pathspecs"] if backend == "ngit" else args
                self.assertEqual(records[0]["args"], expected)
                self.assertEqual(records[0]["stdin"], base64.b64encode(b"binary\x00input\n").decode())
                self.assertEqual(records[0]["pid"], result[3])
                self.assertEqual(self.backend(), backend)

    def test_symlink_resolves_sibling_ngit(self):
        self.fake()
        del self.env["NGIT_COMMAND"]
        installed = self.base / "application/bin"
        installed.mkdir(parents=True)
        shutil.copy2(DISPATCH, installed / "ngit-git")
        shutil.copy2(self.base / "ngit-fake", installed / "ngit")
        link = self.base / "launcher"
        link.symlink_to(installed / "ngit-git")
        self.assertEqual(run([str(link), "status"], self.repo, self.env)[0], 0)
        record = json.loads((self.base / "record").read_text())
        self.assertEqual(record["backend"], "ngit")

    def test_magit_metadata_and_writes(self):
        self.fake()
        self.env["INSIDE_EMACS"] = "30.2,magit"
        for args in (["rev-parse", "--show-toplevel"], ["config", "--get", "user.name"],
                     ["symbolic-ref", "HEAD"], ["cat-file", "-t", "HEAD"]):
            self.dispatch([*MAGIT, *args])
            item = json.loads((self.base / "trace").read_text().splitlines()[-1])
            self.assertEqual((item["backend"], item["reason"]), ("git", "magit-metadata"))
        self.dispatch([*MAGIT, "add", "--", "file"])
        self.assertEqual(self.backend(), "ngit")

    def test_exec_failure_never_replays(self):
        self.fake()
        self.env["NGIT_COMMAND"] = str(self.base / "missing")
        result = self.dispatch(["status"])
        self.assertEqual(result[0], 127)
        self.assertEqual(self.backend(), "ngit")
        self.assertFalse((self.base / "record").exists())

    def test_force_invalid_and_trace_secrets(self):
        self.fake()
        self.env["NGIT_GIT_BACKEND"] = "git"
        self.dispatch(["commit", "-m", "credential=SECRET"])
        self.assertEqual(self.backend(), "git")
        self.assertNotIn("SECRET", (self.base / "trace").read_text())
        self.env["NGIT_GIT_BACKEND"] = "invalid"
        before = (self.base / "record").read_bytes()
        self.assertEqual(self.dispatch(["status"])[0], 2)
        self.assertEqual((self.base / "record").read_bytes(), before)

    def test_classifier_negative_control(self):
        mutant = (DISPATCH.read_text().replace('"--porcelain=v1", "--long",',
                                               '"--porcelain=v1", "--long", "-z",'))
        scope = {"__name__": "mutant"}
        exec(compile(mutant, "mutant", "exec"), scope)
        self.assertIsNotNone(scope["grammar"](["status", "-z"]))
        with self.assertRaises(AssertionError):
            self.assertIsNone(scope["grammar"](["status", "-z"]))

# Records what the chosen backend received. It forwards certificate probes to
# the real git when it stands in for git.
RECORDER = """#!PYTHON -IS
import base64,json,os,sys
a=sys.argv[1:]; tail=a[:]
while tail and tail[0].startswith('-'):
    tail=tail[2:] if tail[0] in ('-C','-c') else tail[1:]
probes=[['config','--null','--list'],['ls-files','--stage','-v','-z'],['ls-files','--debug','-z'],
        ['ls-files','--eol','--cached','--others','--exclude-standard','-z'],
        ['for-each-ref','--count=1','--format=%(refname)','refs/replace'],
        ['var','GIT_ATTR_SYSTEM'],['var','GIT_ATTR_GLOBAL']]
name=os.path.basename(sys.argv[0])
if name!='ngit-fake' and (tail in probes or tail[:2]==['rev-parse','--path-format=absolute']):
    os.execv('REALGIT',['REALGIT',*a])
with open('/proc/self/environ','rb') as f: environ=f.read().split(b'\\0')
b64=lambda x: base64.b64encode(x).decode()
record=dict(backend='ngit' if name=='ngit-fake' else 'git', args=[b64(os.fsencode(x)) for x in a],
            stdin=b64(sys.stdin.buffer.read()), env=sorted(b64(x) for x in environ if x))
with open(os.environ['TEST_RECORD'],'a') as f: f.write(json.dumps(record)+'\\n')
sys.exit(int(os.environ.get('TEST_EXIT','0')))
"""


def differential_cases():
    """(arguments, environment changes); None removes a variable."""
    commands = [
        ["status"], ["status", "--short"], ["status", "-z"], ["status", "--", "file"],
        ["status", "--unknown"], ["diff"], ["diff", "--cached"], ["diff", "file"],
        ["diff", "--", "file"], ["diff", "--", "*.txt"], ["add", "file"], ["add", "-p"],
        ["add", "-u"], ["add", "--", "space file"], ["add", "--", "new\nline"], ["add", ""],
        ["add", os.fsdecode(b"\xff\xfe")], ["commit", "-m", "two words"], ["commit", "-m", ""],
        ["commit", "-m"], ["commit"], ["commit", "-F", "-"], ["commit", "-S", "-m", "x"],
        ["switch", "-c", "topic"], ["switch", "-c"], ["switch", "-c", "a..b"],
        ["switch", "-c", "a~1"], ["switch", "main"], ["switch", "-c", ""], ["switch"],
        ["log"], ["log", "--oneline"], ["log", "-5"], ["log", "-n", "2"], ["log", "-n"],
        ["log", "--max-count=3"], ["log", "--max-count=x"], ["log", "--format=%H"],
        ["log", "main"], ["log", "--"], ["log", "-n", "--all"],
        ["config", "--get", "user.name"], ["config", "--get", "a b"], ["config", "--get"],
        ["config", "--get-all", "user.name"], ["config", "user.name", "x"], ["config"],
        ["rev-parse", "--show-toplevel"], ["rev-parse", "--is-inside-work-tree"],
        ["rev-parse", "HEAD"], ["rev-parse", "--git-dir"], ["rev-parse"],
        ["rev-parse", "--show-toplevel", "x"], ["symbolic-ref", "HEAD"],
        ["symbolic-ref", "--short", "HEAD"], ["symbolic-ref", "HEAD", "refs/heads/x"],
        ["symbolic-ref", "--short"], ["cat-file", "-t", "HEAD"], ["cat-file", "-p", "HEAD..x"],
        ["cat-file", "--batch"], ["cat-file", "-t"], ["cat-file", "-x", "HEAD"],
        ["cat-file", "-tp", "HEAD"], ["branch"], ["branch", "-a"], ["push", "origin"],
        ["for-each-ref"], ["st"], ["status "], [""], ["--"], ["-"], ["--version"], [],
        [os.fsdecode(b"st\xffatus")], ["STATUS"],
    ]
    cases = [(args, {}) for args in commands]
    for leading in (["-P"], ["--no-pager"], ["--literal-pathspecs"], ["-C", "."], ["-C", ""],
                    ["-C", "~x"], ["-C", "-P"], ["-c", "user.name=a b"], ["-c", "core.fsmonitor=true"],
                    ["-c", "color.ui"], ["--bare"], ["--git-dir=.git"], [""], MAGIT):
        for command in (["status"], ["branch"], ["rev-parse", "--show-toplevel"]):
            cases.append(([*leading, *command], {}))
    cases += [(args, {}) for args in (["-C"], ["-c"], ["-P"], ["-C", "status"], ["-c", "status"])]
    for marker in ("30.2,magit", "30.2,comint", "magit", "30.2,magit\n", ",magit",
                   os.fsdecode(b"\xff,magit"), ""):
        for command in (["rev-parse", "--show-toplevel"], ["config", "--get", "user.name"],
                        ["symbolic-ref", "HEAD"], ["cat-file", "-t", "HEAD"], ["status"]):
            cases.append((command, {"INSIDE_EMACS": marker}))
    for backend in ("auto", "git", "", "ngit", "GIT"):
        for command in (["status"], ["branch"], []):
            cases.append((command, {"NGIT_GIT_BACKEND": backend}))
    for real in ("{base}/missing", "{base}/plain", "{base}/script-without-shebang",
                 "{base}/bad-interpreter", "git-fake", "{base}", ""):
        for command in (["status"], ["branch"]):
            cases.append((command, {"NGIT_REAL_GIT": real}))
    for path in ("{base}/path:/usr/bin:/bin", "/nonexistent:{base}/path/:/usr/bin:/bin",
                 ":{base}/path:/usr/bin:/bin", "{base}/path::/usr/bin:/bin", "path:/usr/bin:/bin",
                 "/usr/bin:/bin:"):
        for command in (["status"], ["branch"]):
            cases.append((command, {"NGIT_REAL_GIT": None, "PATH": path}))
    cases.append((["-c", 'echo "$0"'], {"NGIT_REAL_GIT": "/bin/bash"}))
    cases.append((["status"], {"NGIT_GIT_TRACE": ""}))
    cases.append((["branch"], {"NGIT_GIT_TRACE": "{base}/trace"}))
    return cases


class Recording(Fixture):
    def recorders(self):
        script = RECORDER.replace("PYTHON", sys.executable).replace("REALGIT", GIT)
        (self.base / "path").mkdir()
        for name in ("git-fake", "ngit-fake", "path/git"):
            path = self.base / name
            path.write_text(script)
            path.chmod(0o755)
        for name, text, mode in (("plain", script, 0o644), ("script-without-shebang", "exit 0\n", 0o755),
                                 ("bad-interpreter", "#!/nonexistent\n", 0o755)):
            path = self.base / name
            path.write_text(text)
            path.chmod(mode)
        del self.env["NGIT_GIT_TRACE"]
        self.env.pop("INSIDE_EMACS", None)
        self.env.update(NGIT_REAL_GIT=str(self.base / "git-fake"),
                        NGIT_COMMAND=str(self.base / "ngit-fake"))
        self.serial = iter(range(1000000))

    def received(self, command, env, stdin="pipe"):
        """Run command; return status, output and what the backend received."""
        record = self.base / f"record-{next(self.serial)}"
        env = {**env, "TEST_RECORD": str(record)}
        data = b"binary\x00\xff input\n"
        if stdin == "socket":
            ours, theirs = socket.socketpair()
            with ours, theirs:
                ours.sendall(data)
                ours.shutdown(socket.SHUT_WR)
                result = subprocess.run(command, cwd=self.repo, env=env, stdin=theirs,
                                        capture_output=True, timeout=40)
        elif stdin == "null":
            result = subprocess.run(command, cwd=self.repo, env=env, stdin=subprocess.DEVNULL,
                                    capture_output=True, timeout=40)
        else:
            result = subprocess.run(command, cwd=self.repo, env=env, input=data,
                                    capture_output=True, timeout=40)
        items = [json.loads(x) for x in record.read_text().splitlines()] if record.exists() else []
        for item in items:
            item["env"] = [x for x in item["env"]
                           if not base64.b64decode(x).startswith(b"TEST_RECORD=")]
        return result.returncode, result.stdout, result.stderr, items

    def differences(self, script, cases):
        def one(case):
            args, changes = case
            found = []
            for locale in ("C", "C.UTF-8"):
                env = {**self.env, "LC_ALL": locale}
                for key, value in changes.items():
                    if value is None:
                        env.pop(key, None)
                    else:
                        env[key] = value.replace("{base}", str(self.base))
                direct = self.received([str(script), *args], env)
                python = self.received([sys.executable, str(script), *args], env)
                if direct != python:
                    found.append((args, changes, locale, direct, python))
            return found
        with concurrent.futures.ThreadPoolExecutor(4) as pool:
            return [item for found in pool.map(one, cases) for item in found]


@unittest.skipUnless(MODE in ("all", "routing"), "mode")
@unittest.skipUnless(os.path.exists("/proc/self/environ"), "the bash part needs /proc")
class BashPart(Recording):
    def test_same_as_python(self):
        self.recorders()
        cases = differential_cases()
        self.assertGreaterEqual(len(cases), 150)
        self.assertEqual(self.differences(DISPATCH, cases)[:3], [])

    def test_differential_negative_control(self):
        self.recorders()
        text = DISPATCH.read_text()
        old = "status|diff|add|commit) return 1 ;;"
        self.assertEqual(text.count(old), 1)
        mutant = self.base / "mutant"
        mutant.write_text(text.replace(old, "status|diff|add|commit) return 0 ;;"))
        mutant.chmod(0o755)
        found = self.differences(mutant, [(["status"], {})])
        self.assertEqual(len(found), 2)
        for *_, direct, python in found:
            self.assertEqual((direct[3][0]["backend"], python[3][0]["backend"]), ("git", "ngit"))

    def test_environment_unchanged(self):
        self.recorders()
        odd = {"BASH_FUNC_x%%": "() { echo bad; }", "a.b": "1", "x-y": "2", "-n": "3",
               "BASH_ENV": "/nonexistent", "SHELLOPTS": "xtrace", "BASHOPTS": "x", "IFS": "x",
               "PS1": "$ ", "PS2": "> ", "OPTIND": "7", "PPID": "7", "RANDOM": "7", "BASH": "x",
               "LINES": "1", "COLUMNS": "1", "POSIXLY_CORRECT": "1", "MULTI": "a\nPWD=b\n",
               "BYTES": os.fsdecode(b"\xff")}
        variants = [{}, odd, {"SHLVL": "1"}, {"SHLVL": "5", "_": "/usr/bin/x", "OLDPWD": "/"},
                    {"SHLVL": "0", "_": "", "OLDPWD": "/nonexistent", "PWD": "/nonexistent"},
                    {"SHLVL": "abc", "OLDPWD": "/etc/passwd", "PWD": ""}, {"SHLVL": "999"},
                    {"PWD": str(self.repo)}]
        for changes in variants:
            env = {k: v for k, v in self.env.items() if k not in ("SHLVL", "_", "OLDPWD", "PWD")}
            env.update(changes, LC_ALL="C.UTF-8", TEST_RECORD="")
            # One command decided by bash, one that goes through Python.
            for args in (["branch"], ["add", "-p"]):
                for stdin in ("socket", "null", "pipe"):
                    with self.subTest(changes=changes.keys(), args=args, stdin=stdin):
                        status, _, _, items = self.received([str(DISPATCH), *args], env, stdin)
                        self.assertEqual(status, 0)
                        expected = sorted(base64.b64encode(os.fsencode(k) + b"=" + os.fsencode(v)).decode()
                                          for k, v in env.items() if k != "TEST_RECORD")
                        self.assertEqual(items[0]["env"], expected)
                        data = b"" if stdin == "null" else b"binary\x00\xff input\n"
                        self.assertEqual(base64.b64decode(items[0]["stdin"]), data)

    def test_environment_not_in_arguments(self):
        """Other users can read arguments, so values must not appear there."""
        self.recorders()
        log = self.base / "arguments"
        env_program = self.base / "env"
        env_program.write_text(f'#!/bin/sh\nprintf "%s\\n" "$@" >{log}\n')
        env_program.chmod(0o755)
        script = self.base / "with-log"
        script.write_text(DISPATCH.read_text().replace("/usr/bin/env", str(env_program)))
        script.chmod(0o755)
        for args in (["branch"], ["status"]):
            run([str(script), *args], self.repo, {**self.env, "API_TOKEN": "s3cret", "PS1": "shown"})
            lines = log.read_text().splitlines()
            log.unlink()
            self.assertEqual(lines[-1], args[0])
            self.assertIn("PS1=shown", lines)  # The log does see values.
            self.assertFalse([line for line in lines if "s3cret" in line or "API_TOKEN" in line])

    def startup_traces(self, script):
        """Run script where bash startup files and imports would leave traces."""
        marker = self.base / "marker"
        marker.unlink(missing_ok=True)
        startup = self.base / ".bashrc"
        startup.write_text(f": > {marker}\n")
        env = {**self.env, "BASH_ENV": str(startup), "SHELLOPTS": "xtrace",
               **{f"BASH_FUNC_{name}%%": f"() {{ : > {marker}; }}" for name in ("mapfile", "read", "exec")}}
        env.pop("SHLVL", None)
        stderr = self.received([str(script), "branch"], env, "socket")[2]
        return marker.exists() or bool(stderr)

    def test_startup_files_and_functions_ignored(self):
        self.recorders()
        self.assertFalse(self.startup_traces(DISPATCH))
        mutant = self.base / "mutant"
        mutant.write_text(DISPATCH.read_text().replace("#!/bin/bash -p", "#!/bin/bash", 1))
        mutant.chmod(0o755)
        self.assertTrue(self.startup_traces(mutant))

    def test_signals_as_python(self):
        self.recorders()
        self.env["NGIT_REAL_GIT"] = "/bin/cat"
        ignored = [[line for line in self.received([*prefix, str(DISPATCH), "/proc/self/status"],
                                                  self.env)[1].splitlines() if line.startswith(b"SigIgn")]
                   for prefix in ([], [sys.executable])]
        self.assertEqual(len(ignored[0]), 1)
        self.assertEqual(ignored[0], ignored[1])

    def test_git_commands_do_not_start_python(self):
        self.recorders()
        trap = self.base / "trap"
        trap.mkdir()
        (trap / "python3").write_text("#!/bin/sh\nexit 99\n")
        (trap / "python3").chmod(0o755)
        self.env["PATH"] = f"{trap}:{self.env['PATH']}"
        for args in (["branch"], ["rev-parse", "HEAD"], ["--version"], ["log", "--all"]):
            with self.subTest(args=args):
                status, _, _, items = self.received([str(DISPATCH), *args], self.env)
                self.assertEqual((status, items[0]["backend"]), (0, "git"))
        self.assertEqual(self.received([str(DISPATCH), "status"], self.env)[0], 99)


@unittest.skipUnless(MODE in ("all", "boundaries"), "mode")
class Boundaries(Fixture):
    def test_explicitly_disabled_system_attributes(self):
        system = self.git("var", "GIT_ATTR_SYSTEM").decode().removesuffix("\n")
        original = os.path.lexists
        for value, expected in (("1", True), ("0", False), ("invalid", False)):
            with self.subTest(value=value), mock.patch.dict(os.environ, {**self.env, "GIT_ATTR_NOSYSTEM": value}, clear=True):
                with mock.patch("os.path.lexists", side_effect=lambda path: True if str(path) == system else original(path)):
                    self.assertEqual(API["certificate"](GIT, ["-C", str(self.repo)], "status"), expected)

    def fallback(self):
        self.dispatch(["status", "--short"])
        self.assertEqual(self.backend(), "git")

    def test_inherited_pager_known_values_or_explicit_no_pager(self):
        self.fake()
        self.env["GIT_PAGER"] = "arbitrary-pager"
        self.dispatch(["add", "file"])
        self.assertEqual(self.backend(), "git")
        self.dispatch(["-c", "user.name=-P", "status"])
        self.assertEqual(self.backend(), "git")
        self.dispatch([*MAGIT, "add", "--", "file"])
        self.assertEqual(self.backend(), "ngit")
        for pager in ("cat", ""):
            self.env["GIT_PAGER"] = pager
            self.dispatch(["add", "file"])
            self.assertEqual(self.backend(), "ngit")

    def test_switch_existing_target_attributes_uses_git(self):
        original = self.git("symbolic-ref", "--short", "HEAD").decode().strip()
        self.git("switch", "-q", "-c", "encoded")
        (self.repo / ".gitattributes").write_text("*.txt working-tree-encoding=UTF-16LE\n")
        (self.repo / "x.txt").write_bytes(b"x\0\n\0")
        self.git("add", ".gitattributes", "x.txt")
        self.git("commit", "-qm", "encoded target")
        self.git("switch", "-q", original)
        self.assertFalse((self.repo / ".gitattributes").exists())
        reference = self.base / "reference"
        shutil.copytree(self.repo, reference)
        args = ["switch", "encoded"]
        expected = run([GIT, *args], reference, self.env)[:3]
        self.assertEqual(self.dispatch(args)[:3], expected)
        self.assertEqual(self.backend(), "git")
        self.assertEqual((self.repo / "x.txt").read_bytes(), b"x\0\n\0")
        self.assertEqual((self.repo / "x.txt").read_bytes(), (reference / "x.txt").read_bytes())

    def test_attributes_sources_fallback_and_utf16_index(self):
        attr = self.repo / ".gitattributes"
        attr.write_text("*.txt working-tree-encoding=UTF-16LE\n")
        (self.repo / "encoded.txt").write_bytes(b"x\0\n\0")
        reference = self.base / "reference"
        shutil.copytree(self.repo, reference)
        args = ["add", "encoded.txt"]
        self.assertEqual(self.dispatch(args)[:3], run([GIT, *args], reference, self.env)[:3])
        self.assertEqual(self.backend(), "git")
        self.assertEqual(self.git("show", ":encoded.txt"), b"x\n")
        self.assertEqual(self.git("rev-parse", ":encoded.txt"),
                         run([GIT, "rev-parse", ":encoded.txt"], reference, self.env)[1])
        attr.unlink()
        (self.repo / ".gitignore").write_text("ignored/\n")
        global_attr = Path(self.git("var", "GIT_ATTR_GLOBAL").decode().removesuffix("\n"))
        for source in (self.repo / "ignored/deep/.gitattributes",
                       self.repo / ".git/info/attributes", global_attr):
            with self.subTest(source=source.name):
                source.parent.mkdir(parents=True, exist_ok=True)
                source.write_text("* ident\n")
                args = ["status", "--short"]
                self.assertEqual(self.dispatch(args)[:3], run([GIT, *args], self.repo, self.env)[:3])
                self.assertEqual(self.backend(), "git")
                source.unlink()
        global_attr.symlink_to(self.base / "missing-attributes")
        self.fallback()
        global_attr.unlink()
        external = self.base / "external"
        external.mkdir()
        (external / ".gitattributes").write_text("* ident\n")
        link = self.repo / "linked"
        link.symlink_to(external, target_is_directory=True)
        self.fallback()
        link.unlink()
        # A relative XDG path is interpreted after Git's -C; never guess it
        # relative to the dispatcher's original working directory.
        old_xdg = self.env["XDG_CONFIG_HOME"]
        relative_attr = self.repo / "subproject/default/git/attributes"
        relative_attr.parent.mkdir(parents=True)
        relative_attr.write_text("* ident\n")
        self.env["XDG_CONFIG_HOME"] = "default"
        args = ["-C", "subproject", "status", "--short"]
        self.assertEqual(self.dispatch(args)[:3], run([GIT, *args], self.repo, self.env)[:3])
        self.assertEqual(self.backend(), "git")
        self.env["XDG_CONFIG_HOME"] = old_xdg
        relative_attr.unlink()
        attr.write_text("* ident\n")
        self.git("add", ".gitattributes")
        attr.unlink()
        self.fallback()  # An index-only attributes file remains active.

    def test_revision_paths_and_ranges_use_exact_git(self):
        for args in (["rev-parse", "HEAD..HEAD"], ["rev-parse", "file"],
                     ["rev-parse", "HEAD"], ["rev-parse", "--verify", "HEAD"],
                     ["rev-parse", "--abbrev-ref", "HEAD"]):
            with self.subTest(args=args):
                self.assertEqual(self.dispatch(args)[:3], run([GIT, *args], self.repo, self.env)[:3])
                self.assertEqual(self.backend(), "git")

    def test_autocrlf_input_diff_warning_bytes(self):
        self.git("config", "core.autocrlf", "input")
        (self.repo / "file").write_bytes(b"one\r\ntwo\r\n")
        args = ["diff", "--", "file"]
        expected = run([GIT, *args], self.repo, self.env)[:3]
        self.assertIn(b"warning:", expected[2])
        self.assertEqual(self.dispatch(args)[:3], expected)
        self.assertEqual(self.backend(), "git")

    def test_i18n_log_encoding_uses_exact_git(self):
        self.git("commit", "--allow-empty", "-qm", "caf\u00e9")
        self.git("config", "i18n.logOutputEncoding", "ISO-8859-1")
        args = ["log", "--oneline", "-1"]
        expected = run([GIT, *args], self.repo, self.env)[:3]
        self.assertIn(b"caf\xe9", expected[1])
        self.assertEqual(self.dispatch(args)[:3], expected)
        self.assertEqual(self.backend(), "git")

    def test_clean_and_config_rejections(self):
        self.fake()
        self.dispatch(["status"])
        self.assertEqual(self.backend(), "ngit")
        for key, value in (("filter.lfs.clean", "cat"), ("commit.gpgsign", "true"),
                           ("tag.gpgsign", "true"), ("core.fsmonitor", "true"),
                           ("core.sparseCheckout", "true"), ("core.splitIndex", "true"),
                           ("extensions.worktreeConfig", "true")):
            with self.subTest(key=key):
                self.git("config", key, value)
                self.fallback()
                self.git("config", "--unset", key)

    def test_explicitly_disabled_policies(self):
        self.fake()
        for key in ("core.autocrlf", "core.fsmonitor", "core.splitindex",
                    "core.sparsecheckout", "core.sparsecheckoutcone"):
            with self.subTest(key=key):
                self.git("config", key, "false")
                self.dispatch(["status", "--short"])
                self.assertEqual(self.backend(), "ngit")

    def test_autocrlf_input_lf_add(self):
        self.fake()
        self.git("config", "core.autocrlf", "input")
        self.dispatch(["add", "--", "file"])
        self.assertEqual(self.backend(), "ngit")

    def test_autocrlf_input_untracked_crlf_all_add(self):
        self.fake()
        self.git("config", "core.autocrlf", "input")
        (self.repo / "fresh").write_bytes(b"new\r\n")
        for args in (["add", "fresh"], ["add", "-A"], ["add", "--all"]):
            self.dispatch(args)
            self.assertEqual(self.backend(), "git")

    def test_force_add_ignored_crlf_preserves_git_argv(self):
        self.fake()
        self.git("config", "core.autocrlf", "input")
        (self.repo / ".gitignore").write_text("ignored\n")
        (self.repo / "ignored").write_bytes(b"ignored\r\n")
        for args in (["add", "-f", "ignored"], ["add", "--force", "ignored"]):
            self.dispatch(args)
            self.assertEqual(self.backend(), "git")
            record = json.loads((self.base / "record").read_text().splitlines()[-1])
            self.assertEqual(record["args"], args)

    def test_status_default_config_uses_git_bytes(self):
        for key, args in (("status.short", ["status"]),
                          ("status.branch", ["status", "--short"])):
            self.git("config", key, "true")
            self.assertEqual(self.dispatch(args)[:3], run([GIT, *args], self.repo, self.env)[:3])
            self.assertEqual(self.backend(), "git")
            self.git("config", "--unset", key)

    def test_replacement_log_loose_and_packed(self):
        tree = self.git("rev-parse", "HEAD^{tree}").decode().strip()
        replacement = self.git("commit-tree", tree, "-m", "replacement").decode().strip()
        self.git("replace", "HEAD", replacement)
        for packed in (False, True):
            if packed:
                self.git("pack-refs", "--all")
            args = ["log", "--oneline", "-3"]
            expected = run([GIT, *args], self.repo, self.env)[:3]
            self.assertIn(b"replacement", expected[1])
            self.assertEqual(self.dispatch(args)[:3], expected)
            self.assertEqual(self.backend(), "git")

    def test_encoded_commit_fallback_matches_git_sha(self):
        self.git("config", "i18n.commitEncoding", "ISO-8859-1")
        reference = self.base / "reference"
        shutil.copytree(self.repo, reference)
        args = ["commit", "--allow-empty", "-q", "-m", "caf\u00e9"]
        expected = run([GIT, *args], reference, self.env)[:3]
        self.assertEqual(self.dispatch(args)[:3], expected)
        self.assertEqual(self.backend(), "git")
        self.assertEqual(self.git("rev-parse", "HEAD"),
                         run([GIT, "rev-parse", "HEAD"], reference, self.env)[1])
        self.assertIn(b"encoding ISO-8859-1\n", self.git("cat-file", "-p", "HEAD"))

    def test_special_index_flags(self):
        for option, undo in (("--assume-unchanged", "--no-assume-unchanged"),
                             ("--skip-worktree", "--no-skip-worktree")):
            self.git("update-index", option, "file")
            self.fallback()
            self.git("update-index", undo, "file")
        (self.repo / "intent").write_text("new\n")
        self.git("add", "-N", "intent")
        self.fallback()

    def test_env_and_operation_boundaries(self):
        for key in ("GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE", "GIT_LITERAL_PATHSPECS",
                    "GIT_CONFIG_COUNT", "GIT_OBJECT_DIRECTORY"):
            with self.subTest(key=key):
                self.env[key] = "1"
                self.fallback()
                del self.env[key]
        (self.repo / ".git/MERGE_HEAD").touch()
        self.fallback()

    def test_include_is_effective(self):
        included = self.base / "included"
        included.write_text('[filter "hidden"]\n clean = cat\n')
        self.git("config", "include.path", str(included))
        self.fallback()

    def test_certificate_probe_error_and_timeout(self):
        globals_ = ["-C", str(self.repo)]
        with mock.patch.dict(os.environ, self.env, clear=True):
            self.assertTrue(API["certificate"](GIT, globals_))
            with mock.patch.object(subprocess, "Popen", side_effect=OSError("unavailable")) as popen:
                self.assertFalse(API["certificate"](GIT, globals_))
                popen.assert_called()
            child = mock.Mock()
            child.wait.side_effect = [subprocess.TimeoutExpired("git", 5), 0]
            with mock.patch.object(subprocess, "Popen", return_value=child):
                self.assertFalse(API["certificate"](GIT, globals_))
            child.kill.assert_called_once()
            self.assertEqual(child.wait.call_count, 2)  # Reaped after the kill.

    def test_certificate_output_limit_and_deadline_cleanup(self):
        def stand_in(word, action):
            path = self.base / "git-slow"
            path.write_text(f'''#!/bin/sh
for a; do [ "$a" = {word} ] && {action}; done
exec {GIT} "$@"
''')
            path.chmod(0o755)
            return str(path)

        globals_ = ["-C", str(self.repo)]
        with mock.patch.dict(os.environ, self.env, clear=True):
            # NUL bytes are empty config items: only the size can reject them.
            for size, expected in ((8 * 1024 * 1024 - 4096, True), (9 * 1024 * 1024, False)):
                git = stand_in("--list", f"head -c {size} /dev/zero")
                self.assertEqual(API["certificate"](git, globals_), expected)
            git = stand_in("ls-files", "exec sleep 30")
            started = []
            original = subprocess.Popen
            with mock.patch.object(subprocess, "Popen",
                                   lambda *a, **k: started.append(original(*a, **k)) or started[-1]):
                begin = time.monotonic()
                self.assertFalse(API["certificate"](git, globals_))
            self.assertLess(time.monotonic() - begin, 9)
            self.assertTrue(all(process.returncode is not None for process in started))

    def test_sha256_bare_invalid_and_indirection(self):
        original = self.repo
        for name, args in (("sha256", ["--object-format=sha256"]), ("bare", ["--bare"])):
            self.repo = self.base / name
            self.repo.mkdir()
            self.git("init", "-q", *args)
            self.fallback()
        self.repo = self.base
        self.fallback()
        self.repo = original
        self.git("worktree", "add", "-q", str(self.base / "linked"), "-b", "linked")
        self.repo = self.base / "linked"
        self.fallback()

    def test_submodule_hook_and_split_index(self):
        (self.repo / ".gitmodules").touch()
        self.fallback()
        (self.repo / ".gitmodules").unlink()
        hook = self.repo / ".git/hooks/pre-commit"
        hook.write_text("#!/bin/sh\nexit 0\n")
        hook.chmod(0o755)
        self.fallback()
        hook.unlink()
        self.git("update-index", "--split-index")
        self.fallback()

    def test_gitlink_without_gitmodules(self):
        head = self.git("rev-parse", "HEAD").decode().strip()
        self.git("update-index", "--add", "--cacheinfo", "160000", head, "submodule")
        self.fallback()


@unittest.skipUnless(MODE in ("all", "e2e"), "mode")
class EndToEnd(Fixture):
    def test_normal_inherited_cat_add_commit(self):
        self.env.pop("INSIDE_EMACS", None)
        self.env.update(GIT_PAGER="cat",
                        NGIT_NELISP=os.environ.get("NGIT_NELISP") or shutil.which("nelisp"))
        (self.repo / "file").write_bytes(b"one\ntwo\n")
        reference = self.base / "reference"
        shutil.copytree(self.repo, reference)
        for args in (["add", "--", "file"], ["commit", "-q", "-m", "CLI inherited cat"]):
            expected = run([GIT, *args], reference, self.env)[:3]
            self.assertEqual(self.dispatch(args)[:3], expected)
            self.assertEqual(self.backend(), "ngit")
        self.assertEqual(self.git("rev-parse", "HEAD"),
                         run([GIT, "rev-parse", "HEAD"], reference, self.env)[1])
        self.assertEqual(self.git("show", "HEAD:file"), b"one\ntwo\n")

    def test_magit_no_pager_inherited_pager_add_commit(self):
        self.env.update(GIT_PAGER="cat", INSIDE_EMACS="30.2,magit",
                        NGIT_NELISP=os.environ.get("NGIT_NELISP") or shutil.which("nelisp"))
        (self.repo / "file").write_bytes(b"one\ntwo\n")
        reference = self.base / "reference"
        shutil.copytree(self.repo, reference)
        for command in (["add", "--", "file"], ["commit", "-q", "-m", "Magit inherited pager"]):
            args = [*MAGIT, *command]
            expected = run([GIT, *args], reference, self.env)[:3]
            self.assertEqual(self.dispatch(args)[:3], expected)
            self.assertEqual(self.backend(), "ngit")
        self.assertEqual(self.git("rev-parse", "HEAD"),
                         run([GIT, "rev-parse", "HEAD"], reference, self.env)[1])
        self.assertEqual(self.git("show", "HEAD:file"), b"one\ntwo\n")

    def test_switch_create_current_certified_tree(self):
        self.env["NGIT_NELISP"] = os.environ.get("NGIT_NELISP") or shutil.which("nelisp")
        reference = self.base / "reference"
        shutil.copytree(self.repo, reference)
        args = ["switch", "-c", "topic"]
        expected = run([GIT, *args], reference, self.env)[:3]
        self.assertEqual(self.dispatch(args)[:3], expected)
        self.assertEqual(self.backend(), "ngit")
        self.assertEqual(self.git("branch", "--show-current"), b"topic\n")
        self.assertEqual((self.repo / "file").read_bytes(), b"one\n")

    def test_autocrlf_input_crlf_parity(self):
        self.env["NGIT_NELISP"] = os.environ.get("NGIT_NELISP") or shutil.which("nelisp")
        self.git("config", "core.autocrlf", "input")
        (self.repo / "file").write_bytes(b"one\r\ntwo\r\n")
        # Keep conversion warnings independent of racy-index timestamp timing.
        os.utime(self.repo / "file", (1600000000, 1600000000))
        reference = self.base / "reference"
        shutil.copytree(self.repo, reference)
        for args in (["status", "--porcelain"], ["add", "--", "file"],
                     ["commit", "-q", "-m", "CRLF input"]):
            with self.subTest(args=args):
                expected = run([GIT, *args], reference, self.env)[:3]
                actual = self.dispatch(args)[:3]
                self.assertEqual(self.backend(), "git" if args[0] == "add" else "ngit")
                self.assertEqual(actual, expected)
        self.assertEqual(self.git("rev-parse", "HEAD"),
                         run([GIT, "rev-parse", "HEAD"], reference, self.env)[1])
        for repo in (self.repo, reference):
            (repo / "fresh").write_bytes(b"new\r\n")
            os.utime(repo / "fresh", (1600000000, 1600000000))
        for args in (["add", "-A"], ["commit", "-q", "-m", "untracked CRLF"]):
            expected = run([GIT, *args], reference, self.env)[:3]
            self.assertEqual(self.dispatch(args)[:3], expected)
            self.assertEqual(self.backend(), "git" if args[0] == "add" else "ngit")
        self.assertEqual(self.git("rev-parse", "HEAD"),
                         run([GIT, "rev-parse", "HEAD"], reference, self.env)[1])

    def test_real_read_and_write_parity(self):
        runtime = os.environ.get("NGIT_NELISP") or shutil.which("nelisp")
        self.assertTrue(runtime, "NGIT_NELISP or nelisp executable required")
        self.env["NGIT_NELISP"] = runtime
        (self.repo / "file").write_text("one\ntwo\n")
        commands = [["status", "--porcelain"], ["diff"], ["diff", "--stat"],
                    [*MAGIT, "diff", "--", "file"], ["log", "--oneline", "-1"],
                    ["config", "--get", "user.name"], ["rev-parse", "--is-inside-work-tree"],
                    ["symbolic-ref", "--short", "HEAD"], ["cat-file", "-t", "HEAD"]]
        for args in commands:
            with self.subTest(args=args):
                expected = run([GIT, *args], self.repo, self.env)[:3]
                actual = self.dispatch(args)[:3]
                self.assertEqual(self.backend(), "ngit")
                self.assertEqual(actual, expected)
        self.assertEqual(self.dispatch(["add", "--", "file"])[0], 0)
        self.assertEqual(self.backend(), "ngit")
        self.assertEqual(self.git("diff", "--cached", "--name-only"), b"file\n")
        self.assertEqual(self.dispatch(["commit", "-q", "-m", "second"])[0], 0)
        self.assertEqual(self.backend(), "ngit")
        self.assertEqual(self.git("log", "-1", "--format=%s"), b"second\n")
        self.assertEqual(self.dispatch(["switch", "-c", "topic"])[0], 0)
        self.assertEqual(self.backend(), "ngit")
        self.assertEqual(self.git("branch", "--show-current"), b"topic\n")
        (self.repo / "*.txt").write_text("literal\n")
        args = [*MAGIT, "add", "--", "*.txt"]
        self.assertEqual(self.dispatch(args)[0], 0)
        self.assertEqual(self.backend(), "git")
        self.assertEqual(self.git("diff", "--cached", "--name-only"), b"*.txt\n")


if __name__ == "__main__":
    if MODE not in ("all", "routing", "boundaries", "e2e"):
        raise SystemExit("expected routing, boundaries, e2e, or all")
    unittest.main(verbosity=2)
