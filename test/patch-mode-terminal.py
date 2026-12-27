#!/usr/bin/env python3
"""Patch mode at a live terminal, compared with git: exit status and state.

Each case answers prompts on a pseudo-terminal, changes things while a
prompt waits, or sends a signal at a prompt or while a hook, a diff filter
or an editor runs.  Words given as arguments select cases.  NGIT names the
program under test.  Output text is not compared.
"""

import os
import pty
import re
import select
import shutil
import signal
import subprocess
import sys
import tempfile
import time
from concurrent.futures import ThreadPoolExecutor

HERE = os.path.dirname(os.path.abspath(__file__))
NGIT = os.environ.get("NGIT", os.path.join(HERE, os.pardir, "bin", "ngit"))
ENV = dict(os.environ, LC_ALL="C", TERM="xterm", GIT_EDITOR="true",
           GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           GIT_AUTHOR_NAME="a", GIT_AUTHOR_EMAIL="a@x",
           GIT_COMMITTER_NAME="a", GIT_COMMITTER_EMAIL="a@x",
           GIT_AUTHOR_DATE="1700000000 +0000", GIT_COMMITTER_DATE="1700000000 +0000")

SEED = ("git init -q -b main; seq 1 40 >f; seq 1 40 >h; echo x >k; git add .;"
        " git commit -qm c0; sed -i -e 's/^3$/three/' -e 's/^20$/twenty/' -e 's/^38$/last/' f;"
        " sed -i 's/^5$/five/' h")
STATE = ("git status --porcelain; git diff --cached; echo ==; git diff; echo ==;"
         " git stash list; git stash show -p 2>/dev/null; git log --format=%s; ls -A;"
         # git itself leaves its temporary stash index behind on a signal.
         " ls .git | grep -v -e '^COMMIT_EDITMSG$' -e '^index\\.stash\\.'; cat ../mask 2>/dev/null; md5sum f h k")

# What a slow hook, filter or editor does: say it runs, record its signal
# mask, then wait.  The mask is that of grep: a shell blocks its signals for
# a moment while it starts a program.
SLOW = "#!/bin/sh\\ngrep SigBlk /proc/self/status >../mask\\ntouch ../running\\nsleep 1.5\\n"


def script(path, tail=""):
    return "printf '%s%s' >%s; chmod +x %s; " % (SLOW, tail, path, path)


HOOK = script(".git/hooks/pre-commit") + "echo s >>k; git add k"
EDITOR = script("../editor")
EDIT = EDITOR + "git config core.editor \"$PWD/../editor\""
FILTER = (script("../filter", "cat\\n") + "git config interactive.diffFilter \"$PWD/../filter\";"
          " git config color.ui always")

# Steps: text to type, "!COMMAND" to run while a prompt waits (then y),
# "~" to wait for the slow program, (signal, to-the-whole-group) to send.
INT, TERM, HUP = signal.SIGINT, signal.SIGTERM, signal.SIGHUP
CASES = {
    "add": (["add", "-p"], ["y\n", "n\n", "y\n", "q\n"]),
    "add-change": (["add", "-p"], ["y\n", "!sed -i s/^39$/MINE/ f", "y\n", "y\n"]),
    "checkout-change": (["checkout", "-p"], ["y\n", "!echo MINE >>k", "n\n", "n\n"]),
    "restore-change": (["restore", "-p", "."], ["y\n", "!rm f; echo MINE >f", "n\n", "y\n"]),
    "stash-change": (["stash", "-p"], ["y\n", "!sed -i s/three/MINE/ f", "n\n", "n\n"]),
    "add-lock": (["add", "-p"], ["y\n", "!touch .git/index.lock", "y\n", "n\n"]),
    "checkout-lock": (["checkout", "-p"], ["y\n", "!touch .git/index.lock", "y\n", "n\n"]),
    "stash-lock": (["stash", "-p"], ["y\n", "!touch .git/index.lock", "y\n", "n\n"]),
    "commit-lock": (["commit", "-p", "-mc"], ["y\n", "!touch .git/index.lock", "y\n", "n\n"]),
    "commit-locked": (["commit", "-p", "-mc"], [], "touch .git/index.lock"),
    "commit-unborn-int": (["commit", "-p", "-mc"], ["y\n", (INT, True)],
                          "git checkout -q --orphan u; git rm -rqf .; echo a >a; git add -N a"),
}
for name, argv in (("add", ["add", "-p"]), ("reset", ["reset", "-p"]),
                   ("checkout", ["checkout", "-p"]), ("restore", ["restore", "-p", "."]),
                   ("commit", ["commit", "-p", "-mc"]), ("stash", ["stash", "-p"])):
    for number in (INT, TERM, HUP):
        setup = "git add h" if name == "reset" else ""
        CASES["%s-%s" % (name, number.name)] = (argv, ["y\n", (number, True)], setup)
for number, group in ((INT, True), (TERM, False), (HUP, False)):
    tag = number.name
    CASES["hook-" + tag] = (["commit", "-p", "-mc"], ["y\n", "n\n", "n\n", "n\n", "~", (number, group)], HOOK)
    CASES["filter-" + tag] = (["commit", "-p", "-mc"], ["~", (number, group)], FILTER)
    CASES["editor-e-" + tag] = (["commit", "-p", "-mc"], ["e\n", "~", (number, False), "n\n", "n\n", "n\n"], EDIT)
    CASES["editor-msg-" + tag] = (["commit", "-p"], ["y\n", "n\n", "n\n", "n\n", "~", (number, False)], EDIT)


def sh(command, cwd):
    return subprocess.run(command, shell=True, cwd=cwd, env=ENV, capture_output=True,
                          stdin=subprocess.DEVNULL, timeout=30).stdout


def run(program, top, argv, steps, setup=""):
    work = os.path.join(top, "w")
    os.makedirs(work)
    sh(SEED, work)
    if setup:
        sh(setup, work)
    env = dict(ENV)
    if "editor" in setup:
        del env["GIT_EDITOR"]
    main, side = pty.openpty()
    process = subprocess.Popen([program] + argv, cwd=work, env=env, stdin=side, stdout=side,
                               stderr=side, close_fds=True, start_new_session=True)
    os.close(side)
    out = bytearray()

    def read(seconds, prompt=True):
        start, end = len(out), time.time() + seconds
        while time.time() < end:
            if select.select([main], [], [], 0.02)[0]:
                try:
                    block = os.read(main, 65536)
                except OSError:
                    return
                if not block:
                    return
                out.extend(block)
            if prompt and len(out) > start and re.search(rb"\? (\x1b\[m)?$", out):
                return

    waiting = True
    reached = True
    for step in steps:
        if step == "~":
            end = time.time() + 8
            mark = os.path.join(top, "running")
            while not os.path.exists(mark) and time.time() < end:
                read(0.05, False)
            reached = os.path.exists(mark)
            waiting = False
            continue
        if waiting:
            read(8)
        waiting = True
        if isinstance(step, tuple):
            (os.killpg if step[1] else os.kill)(process.pid, step[0])
            waiting = False
            continue
        if step.startswith("!"):
            sh(step[1:], work)
            step = "y\n"
        try:
            os.write(main, step.encode())
        except OSError:
            break
    end = time.time() + 6
    while process.poll() is None and time.time() < end:
        read(0.1, False)
    status = process.poll()
    if status is None:
        # Both programs wait for more answers in some cases.
        os.killpg(process.pid, signal.SIGKILL)
        process.wait()
        status = "waiting"
    os.close(main)
    time.sleep(0.1)
    if not reached:
        status = "never ran the slow program"
    return status, sh(STATE, work), bytes(out)


def one(name):
    case = CASES[name]
    top = tempfile.mkdtemp(prefix="pmt-")
    try:
        want = run("git", os.path.join(top, "git"), *case)
        got = run(NGIT, os.path.join(top, "ngit"), *case)
    finally:
        shutil.rmtree(top, ignore_errors=True)
    wrong = [what for what, i in (("status", 0), ("state", 1)) if want[i] != got[i]]
    return name, wrong, want, got


def main():
    names = [n for n in CASES if not sys.argv[1:] or any(w in n for w in sys.argv[1:])]
    failed = 0
    with ThreadPoolExecutor(6) as pool:
        for name, wrong, want, got in pool.map(one, names):
            if wrong:
                failed += 1
                print("FAIL %s: %s (git %s, ngit %s)" % (name, " ".join(wrong), want[0], got[0]))
                if len(names) == 1:
                    for label, result in (("git", want), ("ngit", got)):
                        print("--- %s\n%s\n%s" % (label, result[2][-600:].decode(errors="replace"),
                                                  result[1].decode(errors="replace")))
    print("patch-mode-terminal: %d cases, %d failed" % (len(names), failed))
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
