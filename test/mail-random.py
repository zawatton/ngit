#!/usr/bin/env python3
"""Randomly compare the mailsplit command with git 2.47.3."""
import argparse
import base64
import os
import random
import shutil
import subprocess
import sys
import time
import tarfile
import io

ENV = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           LC_ALL="C", GIT_PAGER="cat", PAGER="cat",
           GIT_AUTHOR_DATE="2001-02-03T04:05:06+0000",
           GIT_COMMITTER_DATE="2001-02-03T04:05:06+0000")


def run(argv, cwd, stdin=None):
    p = subprocess.run(argv, cwd=cwd, env=ENV, input=stdin,
                       stdin=subprocess.DEVNULL if stdin is None else None,
                       capture_output=True, timeout=60)
    return p.returncode, p.stdout, p.stderr


def fresh():
    p = subprocess.run(["sh", "-c", 'cd "$(mktemp -d)" || exit 1; pwd'],
                       env=ENV, capture_output=True, check=True)
    return p.stdout.decode().strip()


def make_mail(rng, number):
    senders = [b"alice", b"bob", b"x+tag", "é".encode()]
    body = [b"ordinary body", b">From escaped", b"From body text",
            b"Subject: looks like header", b"", b"patch +line"]
    eol = rng.choice([b"\n", b"\r\n"])
    head = (b"From " + rng.choice(senders) + b" Tue Feb  1 12:00:00 2022" + eol
            + b"Subject: message " + str(number).encode() + eol
            + b"From: Person <p@example.test>" + eol + eol)
    return head + eol.join(rng.choice(body) for _ in range(rng.randrange(1, 7))) + eol


def options(rng):
    out = []
    if rng.random() < .35:
        out.append("-d" + str(rng.choice([3, 4, 5, 6, 7, 8, 9])))
    if rng.random() < .3:
        out.append("-f" + str(rng.randrange(1, 4)))
    out.append("-oout")
    if rng.random() < .4:
        out.append("--keep-cr")
    if rng.random() < .3:
        out.append("-b")
    return out


def snapshot(path):
    result = []
    for root, dirs, files in os.walk(path):
        dirs.sort()
        for name in sorted(files):
            full = os.path.join(root, name)
            result.append((os.path.relpath(full, path), open(full, "rb").read()))
    return result


def one(seed, case, ngit, git, keep):
    rng = random.Random("%s:%d" % (seed, case))
    top = fresh()
    try:
        mode = rng.randrange(4)
        count = rng.randrange(1, 5)
        mails = [make_mail(rng, i) for i in range(count)]
        if mode == 1:
            data = b"Subject: one message\n\nbody\n"
            mails = [data]
        elif mode == 3:
            data = b"Subject: corrupt mailbox\n\nbody\n"
            mails = [data]
        else:
            data = b"".join(mails)
        opts = options(rng)
        if mode == 1 and "-b" not in opts:
            opts.append("-b")
        if mode == 3:
            opts = [x for x in opts if x != "-b"]
        input_name = "Maildir" if mode == 2 else "box"
        collision = rng.random() < .12
        syntax = case % 6
        stdin_data = None
        if mode == 2:
            syntax = 4
        if syntax == 0:
            args, stdin_data = list(opts), data
        elif syntax == 1:
            args, stdin_data = ["out", "-"], data
        elif syntax == 2:
            args, stdin_data = ["out"], data
        elif syntax == 3:
            args = list(opts) + ["--", input_name]
        elif syntax == 4:
            args = list(opts) + [input_name]
        else:
            args = list(opts) + ["--", "-"]
        results, states = [], []
        for tool, label in ((git, "git"), (ngit, "ngit")):
            folder = os.path.join(top, label)
            os.mkdir(folder)
            outdir = os.path.join(folder, "out")
            os.mkdir(outdir)
            if mode == 2:
                newdir = os.path.join(folder, "Maildir", "new")
                os.makedirs(newdir)
                for i, mail in enumerate(mails):
                    with open(os.path.join(newdir, "msg%d" % i), "wb") as f:
                        f.write(mail)
            else:
                with open(os.path.join(folder, "box"), "wb") as f:
                    f.write(data)
            if collision:
                precision = next((int(x[2:]) for x in opts if x.startswith("-d")), 4)
                offset = next((int(x[2:]) for x in opts if x.startswith("-f")), 0) + 1
                with open(os.path.join(outdir, ("%0" + str(precision) + "d") % offset), "wb") as f:
                    f.write(b"KEEP\n")
            code, out, err = run([tool, "mailsplit"] + args, folder, stdin_data)
            results.append((code, out, err))
            states.append(snapshot(folder))
        if results[0] == results[1] and states[0] == states[1]:
            return True, top, args, results, states
        print("seed %s case %d: %r" % (seed, case, args))
        for label, x, y in zip(("status", "stdout", "stderr", "files"),
                               (*results[0], states[0]), (*results[1], states[1])):
            if x != y:
                if label == "files":
                    x = [(n, len(b)) for n, b in x]
                    y = [(n, len(b)) for n, b in y]
                elif label in ("stdout", "stderr"):
                    x, y = x[:300], y[:300]
                print("  %s git=%r ngit=%r" % (label, x, y))
        if keep:
            print("  kept %s" % top)
        else:
            shutil.rmtree(top)
        return False, top, args, results, states
    except Exception:
        if not keep:
            shutil.rmtree(top, ignore_errors=True)
        raise


def one_mailinfo(seed, case, ngit, git, keep):
    rng = random.Random("%s:mailinfo:%d" % (seed, case))
    top = fresh()
    try:
        names = [b"Alice <a@example.test>", b"Bob <b@example.test>", "Zoë <z@example.test>".encode()]
        subjects = [b"hello", b"[PATCH] update", "héllo 日本".encode(), b"=?iso-8859-1?Q?caf=E9?="]
        body = [b"message text", b"", b"---", b"diff --git a/f b/f", b"+new line", b"-old line"]
        eol = rng.choice([b"\n", b"\r\n"])
        headers = (b"From: " + rng.choice(names) + eol + b"Subject: " + rng.choice(subjects) + eol
                   + b"Date: Tue, 1 Feb 2022 12:00:00 +0000" + eol)
        mime = rng.randrange(4)
        if mime == 1:
            headers += b"Content-Type: text/plain; charset=iso-8859-1" + eol
            headers += b"Content-Transfer-Encoding: quoted-printable" + eol
            content = b"R=E9sum=E9 line\n\n---\n+patch\n"
        elif mime == 2:
            headers += b"Content-Type: text/plain; charset=utf-8" + eol
            headers += b"Content-Transfer-Encoding: base64" + eol
            content = base64.b64encode("héllo\n\n---\n+patch\n".encode()) + eol
        elif mime == 3:
            boundary = b"mix-%d" % case
            headers += b"Content-Type: multipart/mixed; boundary=\"" + boundary + b"\"" + eol
            content = (b"--" + boundary + eol + b"Content-Type: text/plain; charset=utf-8" + eol + eol
                       + "body héllo\n\n".encode() + b"--" + boundary + eol
                       + b"Content-Type: text/x-patch" + eol + b"Content-Transfer-Encoding: base64" + eol + eol
                       + base64.b64encode(b"---\n+patch\n") + eol + b"--" + boundary + b"--" + eol)
        else:
            content = eol.join(rng.choice(body) for _ in range(rng.randrange(2, 8))) + eol
        if rng.random() < .3:
            headers += b"Message-ID: <m%d@example.test>" % case + eol
        mail = headers + eol + content
        opts = []
        action = rng.choice([None, "strip", "warn", "nowarn"])
        if action:
            opts.append("--quoted-cr=" + action)
            if b"quoted-printable" in headers and rng.random() < .8:
                mail += b"quoted=0D=0Aline" + eol
        if rng.random() < .25:
            opts.append(rng.choice(["-k", "-b"]))
        if rng.random() < .25:
            opts.append(rng.choice(["-m", "--no-message-id"]))
        if rng.random() < .2:
            opts.append(rng.choice(["--scissors", "--no-scissors"]))
            mail += b"------------------------ >8 ------------------------" + eol + b"discarded text" + eol
        if rng.random() < .15:
            opts.append(rng.choice(["-n", "-u"]))
        if rng.random() < .15:
            opts.extend(["--encoding", rng.choice(["UTF-8", "ISO-8859-1"])])
        results, states = [], []
        for tool, label in ((git, "git"), (ngit, "ngit")):
            folder = os.path.join(top, label)
            os.mkdir(folder)
            run([git, "init", "-q"], folder)
            if case % 2 == 0:
                run([git, "config", "mailinfo.scissors", "true"], folder)
                if b">8" not in mail:
                    mail += b"\n------------------------ >8 ------------------------\ndiscarded tail\n"
            code, out, err = run([tool, "mailinfo"] + opts + ["msg", "patch"], folder, mail)
            results.append((code, out, err))
            states.append(snapshot(folder))
        if results[0] == results[1] and states[0] == states[1]:
            return True, top, ["mailinfo", "msg", "patch"], results, states
        print("seed %s case %d mailinfo args=%r" % (seed, case, opts))
        for label, x, y in zip(("status", "stdout", "stderr", "files"),
                               (*results[0], states[0]), (*results[1], states[1])):
            if x != y:
                if label == "files":
                    x = [(n, len(b), b[:120]) for n, b in x]
                    y = [(n, len(b), b[:120]) for n, b in y]
                elif label in ("stdout", "stderr"):
                    x, y = x[:300], y[:300]
                print("  %s git=%r ngit=%r" % (label, x, y))
        if keep:
            print("  kept %s" % top)
        else:
            shutil.rmtree(top)
        return False, top, ["mailinfo", "msg", "patch"], results, states
    except Exception:
        if not keep:
            shutil.rmtree(top, ignore_errors=True)
        raise


def one_patch_id(seed, case, ngit, git, keep):
    rng = random.Random("%s:patch-id:%d" % (seed, case))
    top = fresh()
    try:
        source = os.path.join(top, "source")
        os.mkdir(source)
        object_format = rng.choice(["sha1", "sha256"])
        run(["git", "init", "-q", "--object-format=" + object_format], source)
        run(["git", "config", "user.name", "A"], source)
        run(["git", "config", "user.email", "a@example.test"], source)
        paths = ["f", "g", "space name", "café", "tab\tname"]
        stream_kind = case % 8
        for name in paths[:rng.randrange(1, 4)]:
            with open(os.path.join(source, name), "w", encoding="utf-8") as f:
                f.write("base %d\nkeep %d\nend\n" % (case, rng.randrange(8)))
        run(["git", "add", "-A"], source)
        run(["git", "commit", "-qm", "base"], source)
        for name in paths:
            full = os.path.join(source, name)
        if stream_kind <= 4 and os.path.exists(full) and rng.random() < .7:
                with open(full, "a", encoding="utf-8") as f:
                    f.write("new %d\n" % rng.randrange(9))
        if stream_kind in (0, 1, 2, 3, 4):
            for n in range(3):
                with open(os.path.join(source, paths[0]), "a", encoding="utf-8") as f:
                    f.write("mail-format %d-%d\n" % (case, n))
                run(["git", "add", "-A"], source)
                run(["git", "commit", "-qm", "change %d" % n], source)
            if stream_kind == 0:
                _, patch, _ = run(["git", "log", "-p", "-3"], source)
            elif stream_kind == 1:
                _, patch, _ = run(["git", "show", "--format=fuller", "HEAD"], source)
            elif stream_kind == 2:
                _, patch, _ = run(["git", "format-patch", "--stdout", "HEAD~3"], source)
            elif stream_kind == 3:
                _, ids, _ = run(["git", "rev-list", "--max-count=3", "HEAD"], source)
                _, patch, _ = run(["git", "diff-tree", "-p", "--stdin"], source, ids)
            else:
                os.chmod(os.path.join(source, paths[0]), 0o755)
                run(["git", "add", "-A"], source)
                run(["git", "commit", "-qm", "mode only"], source)
                _, patch, _ = run(["git", "show", "--format=fuller", "HEAD"], source)
        elif stream_kind == 5:
            old_name, new_name = paths[0], paths[4]
            os.rename(os.path.join(source, old_name), os.path.join(source, new_name))
            run(["git", "add", "-A"], source)
            run(["git", "commit", "-qm", "rename only"], source)
            _, patch, _ = run(["git", "show", "--find-renames", "--format=fuller", "HEAD"], source)
        else:
            with open(os.path.join(source, paths[0]), "wb") as f:
                f.write(b"binary\x00\xff\x01\n")
            run(["git", "add", "-A"], source)
            run(["git", "commit", "-qm", "binary"], source)
            binary_args = [] if stream_kind == 6 else ["--binary"]
            _, patch, _ = run(["git", "show"] + binary_args + ["--format=fuller", "HEAD"], source)
        config_mode = 0 if stream_kind == 5 else case % 3
        opts = (["--stable"] if stream_kind == 5 else
                [] if config_mode else
                [rng.choice(["--stable", "--unstable", "--verbatim"])] if rng.random() < .7 else [])
        run_options = ([opts] if stream_kind < 6 else
                       [["--stable"], ["--unstable"], ["--verbatim"], []])
        results = []
        for tool, label in ((git, "git"), (ngit, "ngit")):
            folder = os.path.join(top, label)
            os.mkdir(folder)
            run(["git", "init", "-q", "--object-format=" + object_format], folder)
            if config_mode == 1:
                run(["git", "config", "patchid.stable", "true"], folder)
            elif config_mode == 2:
                run(["git", "config", "patchid.verbatim", "true"], folder)
            results.append([run([tool, "patch-id"] + mode, folder, patch)
                            for mode in run_options])
        if results[0] == results[1]:
            return True, top, ["patch-id"] + opts, results, []
        print("seed %s case %d patch-id args=%r input=%r" %
              (seed, case, run_options, patch[:700]))
        for mode, left, right in zip(run_options, results[0], results[1]):
            for label, x, y in zip(("status", "stdout", "stderr"), left, right):
                if x != y:
                    print("  %r %s git=%r ngit=%r" %
                          (mode, label, x if isinstance(x, int) else x[:300],
                           y if isinstance(y, int) else y[:300]))
        if keep:
            print("  kept %s" % top)
        else:
            shutil.rmtree(top)
        return False, top, ["patch-id"] + opts, results, []
    except Exception:
        if not keep:
            shutil.rmtree(top, ignore_errors=True)
        raise


def one_get_tar(seed, case, ngit, git, keep):
    rng = random.Random("%s:get-tar:%d" % (seed, case))
    top = fresh()
    try:
        data = b"not a tar\n" if rng.random() < .2 else b""
        if not data:
            source = os.path.join(top, "source")
            os.mkdir(source)
            fmt = rng.choice(["sha1", "sha256"])
            run([git, "init", "-q", "--object-format=" + fmt], source)
            run([git, "config", "user.name", "A"], source)
            run([git, "config", "user.email", "a@example.test"], source)
            with open(os.path.join(source, "f"), "wb") as f:
                f.write(os.urandom(rng.randrange(1, 32)))
            run([git, "add", "-A"], source)
            run([git, "commit", "-qm", "archive"], source)
            if case % 3 == 0:
                _, data, _ = run([git, "archive", "--format=tar", "--prefix=tree/", "HEAD^{tree}"], source)
            elif case % 3 == 1:
                buf = io.BytesIO()
                with tarfile.open(fileobj=buf, mode="w", format=tarfile.PAX_FORMAT) as tf:
                    info = tarfile.TarInfo("member")
                    body = b"comment=" + b"a" * (40 if fmt == "sha1" else 64) + b"\n"
                    info.size = len(body)
                    tf.addfile(info, io.BytesIO(body))
                data = buf.getvalue()
            else:
                _, data, _ = run([git, "archive", "--format=tar", "HEAD"], source)
        results = []
        args = [rng.choice(["-h", "--bad"])] if rng.random() < .04 else []
        for tool, label in ((git, "git"), (ngit, "ngit")):
            folder = os.path.join(top, label)
            os.mkdir(folder)
            results.append(run([tool, "get-tar-commit-id"] + args, folder, data))
        if results[0] == results[1]:
            return True, top, ["get-tar-commit-id"] + args, results, []
        print("seed %s case %d get-tar-commit-id args=%r" % (seed, case, args))
        for label, x, y in zip(("status", "stdout", "stderr"), results[0], results[1]):
            if x != y:
                print("  %s git=%r ngit=%r" % (label, x if isinstance(x, int) else x[:300], y if isinstance(y, int) else y[:300]))
        if keep:
            print("  kept %s" % top)
        else:
            shutil.rmtree(top)
        return False, top, ["get-tar-commit-id"] + args, results, []
    except Exception:
        if not keep:
            shutil.rmtree(top, ignore_errors=True)
        raise


def repo_state(git, cwd, include_worktree=True):
    records = []
    for args in (["rev-parse", "HEAD"], ["show-ref"], ["ls-files", "--stage"],
                 ["cat-file", "--batch-all-objects", "--batch-check"]):
        records.append(run([git] + args, cwd))
    work = []
    if not include_worktree:
        return records, work
    for root, dirs, files in os.walk(cwd):
        dirs[:] = sorted(d for d in dirs if d != ".git")
        for name in sorted(files):
            full = os.path.join(root, name)
            if name == ".git":
                continue
            work.append((os.path.relpath(full, cwd), open(full, "rb").read()))
    return records, work


def one_quiltimport(seed, case, ngit, git, keep):
    top = fresh()
    try:
        object_format = random.Random("%s:quiltformat:%d" % (seed, case)).choice(("sha1", "sha256"))
        file_name = random.Random("%s:quiltname:%d" % (seed, case)).choice(("f", "café\tf"))
        results, states = [], []
        for tool, label in ((git, "git"), (ngit, "ngit")):
            rng = random.Random("%s:quiltimport:%d" % (seed, case))
            folder = os.path.join(top, label)
            os.mkdir(folder)
            init_args = [git, "init", "-q"]
            if object_format == "sha256":
                init_args.append("--object-format=sha256")
            run(init_args, folder)
            run([git, "config", "user.name", "A"], folder)
            run([git, "config", "user.email", "a@example.test"], folder)
            with open(os.path.join(folder, file_name), "w") as f:
                f.write("base %d\n" % case)
            run([git, "add", file_name], folder)
            run([git, "commit", "-qm", "base"], folder)
            patch_dir = os.path.join(folder, "patches")
            os.mkdir(patch_dir)
            patch_names = []
            for i in range(rng.randrange(1, 3)):
                with open(os.path.join(folder, file_name), "a") as f:
                    f.write("patch %d %d\n" % (case, i))
                run([git, "commit", "-qam", "change %d" % i], folder)
                _, patch, _ = run([git, "format-patch", "--stdout", "-1"], folder)
                if case % 3 == 0:
                    patch = b"\n".join(line for line in patch.splitlines() if not line.startswith(b"From: ")) + b"\n"
                name = "p%d.patch" % i
                with open(os.path.join(patch_dir, name), "wb") as f:
                    f.write(patch)
                patch_names.append(name)
            run([git, "reset", "--hard", "-q", "HEAD~%d" % len(patch_names)], folder)
            if case % 5 == 0:
                with open(os.path.join(folder, file_name), "a") as f:
                    f.write("conflict %d\n" % case)
                run([git, "commit", "-qam", "conflicting base"], folder)
            series_dir = os.path.join(folder, "series-meta")
            os.mkdir(series_dir)
            with open(os.path.join(series_dir, "series"), "w") as f:
                f.write("\n".join(name + " -p1 # generated" for name in patch_names) + "\n")
                if case % 2:
                    f.write("missing.patch -p0 # skip\n")
            args = ["quiltimport", "--patches", "patches", "--series", "series-meta/series"]
            if case % 3 == 0:
                args += ["--author", "Specified <specified@example.test>"]
            code, out, err = run([tool] + args, folder)
            results.append((code, out, err))
            states.append(repo_state(git, folder))
        if results[0] == results[1] and states[0] == states[1]:
            return True, top, ["quiltimport", "--patches", "patches"], results, states
        print("seed %s case %d quiltimport" % (seed, case))
        for label, x, y in zip(("status", "stdout", "stderr", "repo"),
                               (*results[0], states[0]), (*results[1], states[1])):
            if x != y:
                print("  %s git=%r ngit=%r" % (label, x if label != "repo" else str(x)[:500],
                                                 y if label != "repo" else str(y)[:500]))
        if keep:
            print("  kept %s" % top)
        else:
            shutil.rmtree(top)
        return False, top, ["quiltimport", "--patches", "patches"], results, states
    except Exception:
        if not keep:
            shutil.rmtree(top, ignore_errors=True)
        raise


def one_am(seed, case, ngit, git, keep):
    top = fresh()
    try:
        mode = random.Random("%s:am:%d" % (seed, case)).choice(
            ("mail", "maildir", "mime", "mboxrd", "message-id", "scissors", "quoted-cr",
             "stgit", "hg", "show-current", "linked", "subdir", "bare"))
        object_format = random.Random("%s:am-format:%d" % (seed, case)).choice(("sha1", "sha256"))
        file_name = random.Random("%s:am-name:%d" % (seed, case)).choice(("f", "café\tf"))
        results, states = [], []
        for tool, label in ((git, "git"), (ngit, "ngit")):
            folder = os.path.join(top, label)
            os.mkdir(folder)
            init_args = [git, "init", "-q"]
            if object_format == "sha256":
                init_args.append("--object-format=sha256")
            run(init_args, folder)
            run([git, "config", "user.name", "A"], folder)
            run([git, "config", "user.email", "a@example.test"], folder)
            with open(os.path.join(folder, file_name), "w") as f:
                f.write("base %d\n" % case)
            run([git, "add", file_name], folder)
            run([git, "commit", "-qm", "base"], folder)
            with open(os.path.join(folder, file_name), "a") as f:
                f.write("patch %d\n" % case)
            run([git, "commit", "-qam", "change %d" % case], folder)
            _, patch, _ = run([git, "format-patch", "--stdout", "-1"], folder)
            args = ["am", "--quiet"]
            if mode == "maildir":
                patch_dir = os.path.join(folder, "Maildir", "cur")
                os.makedirs(patch_dir)
                patch_path = os.path.join(patch_dir, "1")
                args.append("Maildir")
            else:
                patch_path = os.path.join(folder, "patch.mail")
                args.append("patch.mail")
            if mode == "mime":
                first, rest = patch.split(b"\n", 1)
                patch = (first + b"\nMIME-Version: 1.0\n"
                         b"Content-Type: text/plain; charset=UTF-8\n"
                         b"Content-Transfer-Encoding: 8bit\n" + rest)
            if mode == "mboxrd":
                args.append("--patch-format=mboxrd")
            if mode == "message-id":
                patch = patch.replace(b"Subject:", b"Message-ID: <random@example.test>\nSubject:", 1)
                args.append("--message")
            if mode == "scissors":
                marker = b"---\n f | "
                patch = patch.replace(marker,
                                      b"discard this text\n--------------------- >8 ---------------------\n---\n f | ", 1)
                args.append("--scis")
            if mode == "quoted-cr":
                marker = b"---\n f | "
                patch = patch.replace(marker, b">quoted text\r\n---\n f | ", 1)
                action = random.Random("%s:am-cr:%d" % (seed, case)).choice(("strip", "warn", "nowarn"))
                args.append("--quoted-cr=" + action)
            if mode in ("stgit", "hg"):
                diff = patch[patch.index(b"diff --git "):]
                if mode == "stgit":
                    patch = (b"Author: A <a@example.test>\n"
                             b"Date: Sat, 3 Feb 2001 04:05:06 +0000\n"
                             b"change\n\n" + diff)
                else:
                    patch = (b"# HG changeset patch\n# User A <a@example.test>\n"
                             b"# Date 981173106 0\nchange\n\n" + diff)
                args = ["am", "--quiet", "--patch-f=" + mode, "patch.mail"]
                patch_path = os.path.join(folder, "patch.mail")
            if mode == "show-current":
                patch = patch.replace(("-base %d" % case).encode(), b"-mismatch", 1)
                args = ["am", "--quiet", "patch.mail"]
            with open(patch_path, "wb") as f:
                f.write(patch)
            run([git, "reset", "--hard", "-q", "HEAD~1"], folder)
            work_folder = folder
            state_folder = folder
            include_worktree = True
            if mode == "linked":
                run([git, "worktree", "add", "-q", "--detach", "linked", "HEAD"], folder)
                work_folder = os.path.join(folder, "linked")
                state_folder = work_folder
                args = ["am", "--quiet", "../patch.mail"]
            elif mode == "subdir":
                work_folder = os.path.join(folder, "subdir")
                os.mkdir(work_folder)
                args = ["am", "--quiet", "../patch.mail"]
            elif mode == "bare":
                work_folder = os.path.join(folder, "bare")
                run([git, "clone", "-q", "--bare", folder, work_folder], folder)
                state_folder = work_folder
                include_worktree = False
                args = ["am", "--quiet", "../patch.mail"]
            tool_results = [run([tool] + args, work_folder)]
            if mode == "show-current":
                tool_results.append(run([tool, "am", "--show-current-patch=diff"], work_folder))
            results.append(tool_results)
            states.append(repo_state(git, state_folder, include_worktree))
        if results[0] == results[1] and states[0] == states[1]:
            return True, top, args, results, states
        print("seed %s case %d am" % (seed, case))
        for label, x, y in zip(("am", "show-current", "repo"),
                               (*results[0], states[0]), (*results[1], states[1])):
            if x != y:
                print("  %s git=%r ngit=%r" % (label, x if label != "repo" else str(x)[:500],
                                                 y if label != "repo" else str(y)[:500]))
        if keep:
            print("  kept %s" % top)
        else:
            shutil.rmtree(top)
        return False, top, args, results, states
    except Exception:
        if not keep:
            shutil.rmtree(top, ignore_errors=True)
        raise


def one_apply(seed, case, ngit, git, keep):
    top = fresh()
    try:
        rng = random.Random("%s:apply:%d" % (seed, case))
        mode = rng.choice(("traditional", "zero", "recount", "directory", "eof", "strip-two",
                           "subdir", "bare", "quoted", "linked", "directory-subdir",
                           "directory-missing-subdir"))
        object_format = random.Random("%s:apply-format:%d" % (seed, case)).choice(("sha1", "sha256"))
        results, states = [], []
        if mode == "zero":
            base = b"alpha\nomega\n"
            patch = b"--- a/f\n+++ b/f\n@@ -1,0 +2 @@\n+middle\n"
            args = ["apply", "--unidiff-z", "patch.diff"]
        elif mode == "recount":
            base = b"alpha\nomega\n"
            patch = b"--- a/f\n+++ b/f\n@@ -1,99 +1,99 @@\n alpha\n+++ body line\n omega\n"
            args = ["apply", "--reco", "patch.diff"]
        elif mode == "directory":
            base = b"alpha\nomega\n"
            patch = b"--- a/f\n+++ b/f\n@@ -1,2 +1,3 @@\n"
            patch += b" alpha\n+++ body line\n omega\n"
            args = ["apply", "--direc=nest", "patch.diff"]
        elif mode == "directory-subdir":
            base = b"alpha\nomega\n"
            patch = (b"--- a/f\n+++ b/f\n@@ -1,2 +1,3 @@\n"
                     b" alpha\n+middle\n omega\n")
            args = ["apply", "--directory=d/e", "../patch.diff"]
        elif mode == "directory-missing-subdir":
            base = b"alpha\nomega\n"
            patch = b""
            prefix = "nest%d/x" % rng.randrange(1000)
            change_line = ("change %d\n" % rng.randrange(10000)).encode()
            new_name = "new%d" % rng.randrange(1000)
            args = ["apply", "--directory=" + prefix, "../patch.diff"]
        elif mode == "eof":
            base = b"alpha"
            patch = (b"--- a/f\n+++ b/f\n@@ -1 +1 @@\n-alpha\n"
                     b"\\ No newline at end of file\n+omega\n\\ No newline at end of file\n")
            args = ["apply", "--inaccurate-eof", "patch.diff"]
        elif mode == "strip-two":
            base = b"alpha\nomega\n"
            patch = (b"--- a/x/f\n+++ b/x/f\n@@ -1,2 +1,3 @@\n"
                     b" alpha\n++++ body line\n omega\n")
            args = ["apply", "-p2", "patch.diff"]
        else:
            base = b"alpha\nomega\n"
            patch = (b"--- a/f\n+++ b/f\n@@ -1,2 +1,3 @@\n"
                     b" alpha\n+++ body line\n omega\n")
            args = ["apply", "patch.diff"]
        for tool, label in ((git, "git"), (ngit, "ngit")):
            folder = os.path.join(top, label)
            if mode == "bare":
                init_args = [git, "init", "-q", "--bare"]
                if object_format == "sha256":
                    init_args.append("--object-format=sha256")
                run(init_args + [folder], top)
                with open(os.path.join(top, "patch.diff"), "wb") as f:
                    f.write(patch)
                code, out, err = run([tool, "apply", "../patch.diff"], folder)
                results.append((code, out, err))
                states.append(repo_state(git, folder, False))
                continue
            os.mkdir(folder)
            init_args = [git, "init", "-q"]
            if object_format == "sha256":
                init_args.append("--object-format=sha256")
            run(init_args, folder)
            file_name = "café\tf" if mode == "quoted" else "f"
            target = (os.path.join(folder, "subdir", file_name) if mode == "subdir"
                      else os.path.join(folder, file_name))
            if mode == "subdir":
                os.makedirs(os.path.dirname(target))
            with open(target, "wb") as f:
                f.write(base)
            if mode in ("quoted", "linked", "directory-subdir", "directory-missing-subdir"):
                run([git, "config", "user.name", "A"], folder)
                run([git, "config", "user.email", "a@example.test"], folder)
                run([git, "add", file_name], folder)
                run([git, "commit", "-qm", "base"], folder)
                if mode == "directory-missing-subdir":
                    with open(target, "ab") as f:
                        f.write(change_line)
                    with open(os.path.join(folder, new_name), "wb") as f:
                        f.write(b"new file\n")
                    run([git, "add", "-A"], folder)
                    run([git, "commit", "-qm", "change"], folder)
                    _, patch, _ = run([git, "diff", "HEAD~1"], folder)
                    run([git, "reset", "--hard", "-q", "HEAD~1"], folder)
                else:
                    with open(target, "ab") as f:
                        f.write(b"+++ new line\n")
                    _, patch, _ = run([git, "diff", "--binary"], folder)
                    run([git, "reset", "--hard", "-q"], folder)
            if mode == "directory":
                os.mkdir(os.path.join(folder, "nest"))
                with open(os.path.join(folder, "nest", "f"), "wb") as f:
                    f.write(base)
            with open(os.path.join(folder, "patch.diff"), "wb") as f:
                f.write(patch)
            work_folder = os.path.join(folder, "subdir") if mode in ("subdir", "directory-subdir", "directory-missing-subdir") else folder
            state_folder = folder
            if mode in ("subdir", "directory-subdir", "directory-missing-subdir"):
                if mode in ("directory-subdir", "directory-missing-subdir"):
                    os.mkdir(work_folder)
                else:
                    args = ["apply", "../patch.diff"]
            elif mode == "linked":
                worktree_result = run([git, "worktree", "add", "-q", "--detach", "linked", "HEAD"], folder)
                if worktree_result[0]:
                    raise RuntimeError("worktree setup failed: %r" % (worktree_result,))
                work_folder = os.path.join(folder, "linked")
                state_folder = work_folder
                args = ["apply", "../patch.diff"]
            code, out, err = run([tool] + args, work_folder)
            results.append((code, out, err))
            states.append(repo_state(git, state_folder))
        if results[0] == results[1] and states[0] == states[1]:
            return True, top, ["apply", "patch.diff"], results, states
        print("seed %s case %d apply" % (seed, case))
        for label, x, y in zip(("status", "stdout", "stderr", "repo"),
                               (*results[0], states[0]), (*results[1], states[1])):
            if x != y:
                print("  %s git=%r ngit=%r" % (label, x if label != "repo" else str(x)[:500],
                                                 y if label != "repo" else str(y)[:500]))
        if keep:
            print("  kept %s" % top)
        else:
            shutil.rmtree(top)
        return False, top, ["apply", "patch.diff"], results, states
    except Exception:
        if not keep:
            shutil.rmtree(top, ignore_errors=True)
        raise


def one_format_patch(seed, case, ngit, git, keep):
    top = fresh()
    try:
        cover = bool(random.Random("%s:format-patch:%d" % (seed, case)).randrange(2))
        file_outputs = bool(random.Random("%s:format-output:%d" % (seed, case)).randrange(2))
        object_format = random.Random("%s:format-format:%d" % (seed, case)).choice(("sha1", "sha256"))
        context = random.Random("%s:format-context:%d" % (seed, case)).choice(("root", "subdir", "bare"))
        results, states = [], []
        for tool, label in ((git, "git"), (ngit, "ngit")):
            rng = random.Random("%s:format-patch:%d" % (seed, case))
            folder = os.path.join(top, label)
            os.mkdir(folder)
            init_args = [git, "init", "-q"]
            if object_format == "sha256":
                init_args.append("--object-format=sha256")
            run(init_args, folder)
            run([git, "config", "user.name", "A"], folder)
            run([git, "config", "user.email", "a@example.test"], folder)
            binary_name = rng.choice(("data.bin", "café\tbinary.bin"))
            data = bytes(rng.getrandbits(8) for _ in range(12000))
            with open(os.path.join(folder, binary_name), "wb") as f:
                f.write(data)
            with open(os.path.join(folder, "note"), "w") as f:
                f.write("base\n")
            run([git, "add", binary_name, "note"], folder)
            run([git, "commit", "-qm", "base"], folder)
            changed = bytearray(data)
            changed[4000:4010] = b"changed!!!"
            with open(os.path.join(folder, binary_name), "wb") as f:
                f.write(changed)
            run([git, "commit", "-qam", "binary change"], folder)
            with open(os.path.join(folder, "note"), "a") as f:
                f.write("second change\n")
            run([git, "commit", "-qam", "text change"], folder)
            work_folder = folder
            state_folder = folder
            include_worktree = True
            if context == "subdir":
                work_folder = os.path.join(folder, "subdir")
                os.mkdir(work_folder)
            elif context == "bare":
                work_folder = os.path.join(folder, "bare")
                run([git, "clone", "-q", "--bare", folder, work_folder], folder)
                run([git, "config", "user.name", "A"], work_folder)
                run([git, "config", "user.email", "a@example.test"], work_folder)
                state_folder = work_folder
                include_worktree = False
            args = (["format-patch", "--stdout", "--cover-letter", "HEAD~2..HEAD"]
                    if cover else ["format-patch", "--stdout", "--bin", "-1"])
            if file_outputs:
                args[1] = "--output-directory=out"
            tool_results = [run([tool] + args, work_folder)]
            if file_outputs:
                tool_results.append(run([tool] + args, work_folder))
            results.append(tool_results)
            states.append(repo_state(git, state_folder, include_worktree))
        if results[0] == results[1] and states[0] == states[1]:
            return True, top, args, results, states
        print("seed %s case %d format-patch" % (seed, case))
        for label, x, y in zip(("format-patch", "repeat", "repo"),
                               (*results[0], states[0]), (*results[1], states[1])):
            if x != y:
                print("  %s git=%r ngit=%r" % (label, x if label != "repo" else str(x)[:500],
                                                 y if label != "repo" else str(y)[:500]))
        if keep:
            print("  kept %s" % top)
        else:
            shutil.rmtree(top)
        return False, top, args, results, states
    except Exception:
        if not keep:
            shutil.rmtree(top, ignore_errors=True)
        raise


def one_cli_options(seed, case, ngit, git, keep):
    cases = [(name, ["-h"]) for name in
             ("mailsplit", "mailinfo", "patch-id", "get-tar-commit-id",
              "quiltimport", "am", "apply", "format-patch")]
    cases += [("mailsplit", ["-o"]), ("mailinfo", ["--encoding"]),
             ("patch-id", ["--stable=bad"]), ("get-tar-commit-id", ["--bad-option"]),
             ("quiltimport", ["--bad-option"]), ("quiltimport", ["--patches"]),
             ("am", ["--bad-option"]), ("am", ["--quoted-cr"]), ("am", ["-Z"]),
             ("apply", ["--bad-option"]), ("apply", ["--directory"]), ("apply", ["-p"]),
             ("apply", ["-Z"]), ("format-patch", ["--bad-option"]),
             ("format-patch", ["--to"])]
    rng = random.Random("%s:cli-options:%d" % (seed, case))
    command, option_args = rng.choice(cases)
    top = fresh()
    try:
        results, states = [], []
        for tool, label in ((git, "git"), (ngit, "ngit")):
            folder = os.path.join(top, label)
            os.mkdir(folder)
            run([git, "init", "-q"], folder)
            run([git, "config", "user.name", "A"], folder)
            run([git, "config", "user.email", "a@example.test"], folder)
            with open(os.path.join(folder, "f"), "w") as f:
                f.write("base\n")
            run([git, "add", "f"], folder)
            run([git, "commit", "-qm", "base"], folder)
            args = [command] + option_args
            results.append(run([tool] + args, folder))
            states.append(repo_state(git, folder))
        if results[0] == results[1] and states[0] == states[1]:
            return True, top, [command] + option_args, results, states
        print("seed %s case %d cli-options %s" % (seed, case, command))
        print("  git=%r ngit=%r" % (results[0], results[1]))
        if keep:
            print("  kept %s" % top)
        else:
            shutil.rmtree(top)
        return False, top, [command] + option_args, results, states
    except Exception:
        if not keep:
            shutil.rmtree(top, ignore_errors=True)
        raise


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("ngit")
    parser.add_argument("--seeds", default="1")
    parser.add_argument("--seconds", type=float, default=0)
    parser.add_argument("--cases", type=int, default=100)
    parser.add_argument("--keep", action="store_true")
    parser.add_argument("--commands", default="mailsplit,mailinfo,patch-id,get-tar-commit-id,quiltimport,am,apply,format-patch,cli-options")
    a = parser.parse_args()
    seeds = []
    for part in a.seeds.split(","):
        lo, _, hi = part.partition("-")
        seeds.extend(range(int(lo), int(hi or lo) + 1))
    ngit = os.path.abspath(a.ngit)
    git = os.environ.get("GIT_REF", "/tmp/git-ref/bin/git")
    start = time.time()
    total = failed = 0
    seed_index = 0
    case = 0
    while (seed_index < len(seeds) or a.seconds) and (not a.seconds or time.time() - start < a.seconds):
        seed = seeds[seed_index] if seed_index < len(seeds) else seeds[-1] + seed_index - len(seeds) + 1
        if case >= a.cases and not a.seconds:
            seed_index += 1
            case = 0
            continue
        command = random.Random("%s:%d:command" % (seed, case)).choice(a.commands.split(","))
        runner = {"mailinfo": one_mailinfo, "patch-id": one_patch_id,
                   "get-tar-commit-id": one_get_tar, "quiltimport": one_quiltimport,
                   "am": one_am, "apply": one_apply,
                   "format-patch": one_format_patch, "cli-options": one_cli_options}.get(command, one)
        ok, *_ = runner(seed, case, ngit, git, a.keep)
        total += 1
        failed += not ok
        case += 1
        if not a.seconds and case >= a.cases:
            seed_index += 1
            case = 0
    print("cases %d differences %d" % (total, failed))
    return 1 if total == 0 or failed else 0


if __name__ == "__main__":
    sys.exit(main())
