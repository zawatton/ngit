#!/usr/bin/env python3
"""Run the hand-authored pack and maintenance option matrix against Git."""
import hashlib
import os
import shutil
import shlex
import struct
import subprocess
import sys
import tempfile
import zlib
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
GIT = "/tmp/git-ref/bin/git"
NGIT = str(ROOT / "bin/ngit")
ENV = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           GIT_AUTHOR_NAME="Hand Case", GIT_AUTHOR_EMAIL="hand@example.test",
           GIT_COMMITTER_NAME="Hand Case", GIT_COMMITTER_EMAIL="hand@example.test",
           LC_ALL="C", GIT_PAGER="cat", PAGER="cat")


def run(program, cwd, args, data=b"", env=ENV):
    return subprocess.run([program] + args, cwd=cwd, env=env, input=data,
                          capture_output=True, timeout=60)


def state(repo):
    found = []
    for parent, dirs, files in os.walk(repo):
        dirs.sort()
        for name in sorted(files):
            path = os.path.join(parent, name)
            rel = os.path.relpath(path, repo)
            if os.path.islink(path):
                found.append((rel, "link", os.readlink(path)))
            else:
                with open(path, "rb") as stream:
                    content = stream.read()
                if rel == "global-config":
                    content = content.replace(repo.encode(), b"<repo>")
                found.append((rel, "file", content))
    objects = run(GIT, repo, ["cat-file", "--batch-all-objects",
                              "--batch-check=%(objectname) %(objecttype)"]).stdout.splitlines()
    return found, sorted(objects)


def make_fixture(base):
    os.mkdir(base)
    run(GIT, base, ["init", "-q", "-b", "main"])
    run(GIT, base, ["config", "gc.auto", "0"])
    for i, name in enumerate(("one file", "é_日本", "line\nname")):
        with open(os.path.join(base, name), "wb") as stream:
            stream.write(("file %d\n" % i).encode())
        run(GIT, base, ["add", "-A"])
        date = f"@160000000{i} +0000"
        dated = dict(ENV, GIT_AUTHOR_DATE=date, GIT_COMMITTER_DATE=date)
        made = run(GIT, base, ["commit", "-qm", "hand %d" % i], env=dated)
        if made.returncode:
            raise RuntimeError(made.stderr.decode(errors="replace"))
    run(GIT, base, ["repack", "-ad"])
    packdir = os.path.join(base, ".git", "objects", "pack")
    commit_pack = next(n for n in sorted(os.listdir(packdir)) if n.endswith(".pack"))
    oid = run(GIT, base, ["hash-object", "-w", "--stdin"], b"manual loose object\n").stdout.strip()
    run(GIT, base, ["pack-objects", ".git/objects/pack/pack"], oid + b"\n")
    return commit_pack


def show_index_inputs():
    fanout = struct.pack(">256I", *([2] * 256))
    magic = b"\xfftOc"
    names = b"\x12" * 20 + b"\x13" * 20
    entry = struct.pack(">I", 12) + names[:20]
    v2 = magic + struct.pack(">I", 2) + fanout + names + b"\0" * 8
    return {
        "show-index-08": fanout + entry,
        "show-index-09": fanout + entry * 2,
        "show-index-10": magic + struct.pack(">I", 3),
        "show-index-11": struct.pack(">I", 3) + fanout[4:],
        "show-index-12": v2 + struct.pack(">IIQ", 16, 0x80000001, 1 << 33),
        "show-index-13": v2 + struct.pack(">II", 16, 0x80000000),
    }


def unpack_inputs():
    header = b"PACK" + struct.pack(">II", 2, 2)
    first = b"\x33" + zlib.compress(b"abc")
    last = b"\x33" + zlib.compress(b"def")
    body = header + first + last
    incompressible = b"".join(hashlib.sha1(str(i).encode()).digest() for i in range(10))
    truncated_blob = b"PACK" + struct.pack(">II", 2, 1) + b"\xb8\x0c" + zlib.compress(incompressible)[:130]
    trailer = hashlib.sha1(body).digest()
    damaged = header + first[:-1] + bytes([first[-1] ^ 1]) + last
    delta = b"\x66" + bytes([len(first)]) + zlib.compress(b"\x03\x03\x03def")
    orphan_delta = damaged[:-len(last)] + delta
    missing_tree = b"100644 file\0" + b"p" * 20
    missing = b"PACK" + struct.pack(">II", 2, 1) + b"\xa0\x02" + zlib.compress(missing_tree)
    missing_with_blob = header + first + missing[12:]
    malformed = b"PACK" + struct.pack(">II", 2, 1) + b"\x23" + zlib.compress(b"bad")
    bad_type = b"PACK" + struct.pack(">II", 2, 1) + b"\x53" + zlib.compress(b"abc")
    bad_type += hashlib.sha1(bad_type).digest()
    version3 = b"PACK" + struct.pack(">II", 3, 1) + first
    return {
        "unpack-bad-type": bad_type,
        "unpack-recover-bad-type": bad_type,
        "index-pack-bad-type": bad_type,
        "unpack-strict-missing": missing_with_blob + hashlib.sha1(missing_with_blob).digest(),
        "unpack-strict-malformed": malformed + hashlib.sha1(malformed).digest(),
        "unpack-strict-dry-run": missing + hashlib.sha1(missing).digest(),
        "unpack-cruft-object": body + trailer,
        "unpack-recover-checksum": damaged + hashlib.sha1(damaged).digest(),
        "unpack-dry-run-unresolved-delta": orphan_delta + hashlib.sha1(orphan_delta).digest(),
        "unpack-dry-run-unresolved-trailer": orphan_delta + b"x" * 20,
        "unpack-unresolved-delta": orphan_delta + hashlib.sha1(orphan_delta).digest(),
        "unpack-prefix": header + first + last[:-4],
        "unpack-no-trailer": body,
        "unpack-bad-trailer": body + b"Z" * 20,
        "unpack-extra-bytes": body + trailer + b"extra",
        "unpack-prefix-dry-run": header + first + last[:-4],
        "unpack-limit-suffix": body + trailer + b"x" * 200,
        "unpack-limit-prefix": body + trailer,
        "unpack-limit-truncated": truncated_blob,
        "unpack-limit-truncated-exact": truncated_blob,
        "unpack-limit-truncated-recover": truncated_blob,
        "index-pack-keep": body + trailer,
        "index-pack-keep-message": body + trailer,
        "index-pack-keep-existing": body + trailer,
        "index-pack-version-3": version3 + hashlib.sha1(version3).digest(),
        "index-pack-bad-version": b"PACK" + struct.pack(">II", 6, 1),
        "index-pack-no-entry": b"PACK" + struct.pack(">II", 2, 1),
        "index-pack-strict-missing": missing + hashlib.sha1(missing).digest(),
        "index-pack-strict-malformed": malformed + hashlib.sha1(malformed).digest(),
        "index-pack-limit-trailer": body + trailer,
        "index-pack-limit-corrupt": damaged + hashlib.sha1(damaged).digest(),
        "index-pack-short-trailer": body + trailer[:-1],
        "index-pack-extra-bytes": body + trailer + b"extra",
        "index-pack-prefix": header + first + last[:-4],
    }


def prepare_server_packs(repo, case):
    objects = Path(repo, ".git", "objects")
    packdir = objects / "pack"
    index = next(packdir.glob("*.idx"))
    pack = index.with_suffix(".pack")
    for old in packdir.iterdir():
        os.utime(old, (100, 100))
    shutil.copyfile(index, packdir / "loose-alias.idx")
    shutil.copyfile(pack, packdir / "loose-alias.pack")
    os.utime(packdir / "loose-alias.pack", (200, 200))
    (packdir / "pack-no-index.pack").touch()
    if case != "server-info-fresh":
        old_info = f"P {pack.name}\nP loose-alias.pack\n\n"
        if case == "server-info-stale":
            old_info = "P missing.pack\n" + old_info
        (objects / "info" / "packs").write_text(old_info, encoding="ascii")


def prepare_graph(repo, case):
    if case in ("graph-filter-budget", "graph-filter-packed-budget", "graph-replace-empty"):
        return
    if case in ("graph-filter-newer-pack-budget", "graph-filter-tied-packs-budget"):
        dated = dict(ENV, GIT_AUTHOR_DATE="@1600000100 +0000",
                     GIT_COMMITTER_DATE="@1600000100 +0000")
        orphan = run(GIT, repo, ["commit-tree", "HEAD^{tree}", "-m", "separate graph input"],
                     env=dated)
        orphan.check_returncode()
        run(GIT, repo, ["pack-objects", ".git/objects/pack/pack"], orphan.stdout).check_returncode()
        packs = sorted(Path(repo, ".git", "objects", "pack").glob("*.pack"))
        assert len(packs) == 3
        for i, pack in enumerate(packs):
            stamp = 1600002000 + (i if case == "graph-filter-newer-pack-budget" else 0)
            os.utime(pack, (stamp, stamp))
        return
    if case == "graph-filter-reuse":
        run(GIT, repo, ["commit-graph", "write", "--reachable", "--changed-paths",
                        "--max-new-filters=1"]).check_returncode()
        return
    if case in ("graph-split-keep-with-filters", "graph-split-keep-with-filters-corrupt"):
        run(GIT, repo, ["commit-graph", "write", "--reachable"]).check_returncode()
        if case == "graph-split-keep-with-filters-corrupt":
            path = Path(repo, ".git", "objects", "info", "commit-graph")
            data = bytearray(path.read_bytes())
            data[-1] ^= 1
            path.chmod(0o644)
            path.write_bytes(data)
        return
    if case in ("graph-split-keep-corrupt-existing", "graph-split-replace-cached-tree",
                "graph-pack-missing-tree",
                "graph-verify-tree", "graph-fsck-tree", "graph-fsck-connectivity",
                "graph-fsck-disabled"):
        run(GIT, repo, ["commit-graph", "write", "--reachable"]).check_returncode()
        path = Path(repo, ".git", "objects", "info", "commit-graph")
        data = bytearray(path.read_bytes())
        tree = int.from_bytes(data[36:44], "big")
        data[-1 if case == "graph-fsck-connectivity" else tree] ^= 1
        path.chmod(0o644)
        path.write_bytes(data)
        if case == "graph-fsck-disabled":
            run(GIT, repo, ["config", "core.commitGraph", "false"]).check_returncode()
        return
    if case in ("graph-verify-pruned", "graph-verify-pruned-split"):
        date = "@1600000300 +0000"
        dated = dict(ENV, GIT_AUTHOR_DATE=date, GIT_COMMITTER_DATE=date)
        commit = run(GIT, repo, ["commit-tree", "HEAD^{tree}"], b"orphan commit\n", dated)
        commit.check_returncode()
        args = ["commit-graph", "write", "--stdin-commits"]
        if case.endswith("-split"):
            args.append("--split=no-merge")
        run(GIT, repo, args, commit.stdout).check_returncode()
        oid = commit.stdout.decode().strip()
        path = Path(repo, ".git", "objects", oid[:2], oid[2:])
        os.utime(path, (1, 1))
        run(GIT, repo, ["prune", "--expire=now"]).check_returncode()
        assert not path.exists()
        return
    if case in ("graph-stdin-packs-bad-offset", "graph-fsck-bad-offset",
                "graph-verify-bad-signature", "graph-pack-bad-signature",
                "graph-pack-with-unknown-chunk"):
        run(GIT, repo, ["commit-graph", "write", "--reachable"]).check_returncode()
        path = Path(repo, ".git", "objects", "info", "commit-graph")
        data = bytearray(path.read_bytes())
        if case.endswith("bad-signature"):
            data[0] ^= 0x40
        for at in range(8, 8 + 12 * data[6], 12):
            if case.endswith("bad-offset") and data[at:at + 4] == b"CDAT":
                data[at + 5] ^= 1
                break
            if case == "graph-pack-with-unknown-chunk" and data[at:at + 4] == b"GDA2":
                data[at:at + 4] = b"WDA2"
                break
        path.chmod(0o644)
        path.write_bytes(data)
        return
    if case in ("graph-split-replace-invalid-parent", "graph-pack-invalid-parent"):
        run(GIT, repo, ["commit-graph", "write", "--reachable"]).check_returncode()
        path = Path(repo, ".git", "objects", "info", "commit-graph")
        data = bytearray(path.read_bytes())
        chunks = {bytes(data[i:i + 4]): int.from_bytes(data[i + 4:i + 12], "big")
                  for i in range(8, 8 + 12 * data[6], 12)}
        oid = bytes.fromhex(run(GIT, repo, ["rev-parse", "HEAD"]).stdout.decode().strip())
        oidl = chunks[b"OIDL"]
        position = (data.index(oid, oidl, chunks[b"CDAT"]) - oidl) // len(oid)
        at = chunks[b"CDAT"] + position * (len(oid) + 16) + len(oid)
        data[at:at + 4] = (0x70010000).to_bytes(4, "big")
        path.chmod(0o644)
        path.write_bytes(data)
        return
    if case in ("graph-damaged-reader", "graph-replace-damaged", "graph-verify-damaged",
                "graph-pack-invalid-revision", "graph-server-info-fanout",
                "graph-server-info-force-fanout", "graph-midx-bitmap-fanout",
                "graph-filtered-repack-fanout", "graph-maintenance-auto-fanout",
                "graph-prune-root-fanout", "graph-log-path-fanout"):
        run(GIT, repo, ["commit-graph", "write", "--reachable"]).check_returncode()
        path = Path(repo, ".git", "objects", "info", "commit-graph")
        data = bytearray(path.read_bytes())
        first_chunk = int.from_bytes(data[12:20], "big")
        struct.pack_into(">I", data, first_chunk, 0x7FFFFFFF)
        path.chmod(0o644)
        path.write_bytes(data)
        return
    options = ["--split"] if case == "graph-append-chain" else []
    run(GIT, repo, ["commit-graph", "write", "--reachable", *options]).check_returncode()
    for i in range(2):
        Path(repo, "graph-new").write_text(str(i), encoding="ascii")
        run(GIT, repo, ["add", "graph-new"]).check_returncode()
        date = f"{1700000200 + i} +0000"
        run(GIT, repo, ["commit", "-qm", f"new graph commit {i}"],
            env=dict(ENV, GIT_AUTHOR_DATE=date, GIT_COMMITTER_DATE=date)).check_returncode()


def main():
    command_inputs = show_index_inputs() | unpack_inputs()
    outer = tempfile.mkdtemp(prefix="ngit-pack-hands-")
    os.chdir(outer)
    base = os.path.join(outer, "base")
    commit_pack = make_fixture(base)
    sha256 = os.path.join(outer, "sha256")
    os.mkdir(sha256)
    run(GIT, sha256, ["init", "-q", "--object-format=sha256"])
    with open(os.path.join(sha256, "sha256-file"), "wb") as stream:
        stream.write(b"sha256 hand case\n")
    run(GIT, sha256, ["add", "sha256-file"])
    run(GIT, sha256, ["commit", "-qm", "sha256 fixture"])
    run(GIT, sha256, ["repack", "-ad"])
    sha_packdir = os.path.join(sha256, ".git", "objects", "pack")
    sha_idx = next(n for n in os.listdir(sha_packdir) if n.endswith(".idx"))
    with open(os.path.join(sha_packdir, sha_idx), "rb") as stream:
        sha_index = stream.read()
    packdir = os.path.join(base, ".git", "objects", "pack")
    packname = commit_pack
    idxname = packname[:-5] + ".idx"
    with open(os.path.join(packdir, packname), "rb") as stream:
        pack = stream.read()
    with open(os.path.join(packdir, idxname), "rb") as stream:
        index = stream.read()
    head = run(GIT, base, ["rev-parse", "HEAD"]).stdout.strip()
    rows = []
    table = ROOT / "test/packs-manual-cases.tsv"
    for line in table.read_text(encoding="utf-8").splitlines()[1:]:
        case, invocation, condition = line.split("\t", 2)
        command = shlex.split(invocation)
        rows.append((case, command, condition))
    failures = 0
    executed = 0
    for case, command, condition in rows:
        wanted = os.environ.get("PACKS_HAND_ONLY")
        if wanted and case not in wanted.split(","):
            continue
        ref = os.path.join(outer, "git-" + case)
        ngit = os.path.join(outer, "ngit-" + case)
        shutil.copytree(base, ref)
        shutil.copytree(base, ngit)
        if case == "repack-first-pack-filter":
            packdir = Path(ref, ".git", "objects", "pack")
            inputs = [path.read_bytes() for path in packdir.glob("*.pack")]
            for path in packdir.iterdir():
                path.unlink()
            for data in inputs:
                run(GIT, ref, ["unpack-objects", "-q"], data).check_returncode()
            shutil.rmtree(ngit)
            shutil.copytree(ref, ngit)
        if case in ("repack-incomplete-pack-bitmap", "repack-cruft-filtered-blobs"):
            Path(ref, "one file").write_bytes(b"replacement content\n")
            run(GIT, ref, ["add", "one file"]).check_returncode()
            date = "@1600000200 +0000"
            run(GIT, ref, ["commit", "-qm", "replace tracked content"],
                env=dict(ENV, GIT_AUTHOR_DATE=date, GIT_COMMITTER_DATE=date)).check_returncode()
            if case == "repack-cruft-filtered-blobs":
                run(GIT, ref, ["prune-packed", "-q"]).check_returncode()
                run(GIT, ref, ["repack", "-a", "-d", "-q"]).check_returncode()
            shutil.rmtree(ngit)
            shutil.copytree(ref, ngit)
        if case == "repack-cruft-reuse-compressed":
            for extra in (b"one", b"two"):
                run(GIT, ref, ["hash-object", "-w", "--stdin"],
                    b"reusable cruft content\n" * 32 + extra).check_returncode()
            run(GIT, ref, ["-c", "pack.compression=1", "repack", "--cruft", "-d", "-q"]).check_returncode()
            shutil.rmtree(ngit)
            shutil.copytree(ref, ngit)
        if case == "repack-unpack-retiring-cruft":
            blob = run(GIT, ref, ["hash-object", "-w", "--stdin"], b"unreachable in a cruft pack")
            blob.check_returncode()
            oid = blob.stdout.decode().strip()
            loose = Path(ref, ".git", "objects", oid[:2], oid[2:])
            os.utime(loose, (1600000000, 1600000000))
            run(GIT, ref, ["repack", "--cruft", "-d", "-q"]).check_returncode()
            for mtimes in Path(ref, ".git", "objects", "pack").glob("*.mtimes"):
                path = mtimes.with_suffix(".pack")
                os.utime(path, (1600002000, 1600002000))
            assert not loose.exists()
            shutil.rmtree(ngit)
            shutil.copytree(ref, ngit)
        if case == "gc-partial-bare-sequence":
            source = os.path.join(outer, "partial-source")
            shutil.copytree(base, source)
            local_only = dict(ENV, GIT_ALLOW_PROTOCOL="file")
            run(GIT, source, ["config", "uploadpack.allowFilter", "true"]).check_returncode()
            run(GIT, source, ["config", "uploadpack.allowAnySHA1InWant", "true"]).check_returncode()
            for repo, program in ((ref, GIT), (ngit, NGIT)):
                shutil.rmtree(repo)
                run(GIT, outer, ["clone", "--bare", "--filter=blob:none", "file://" + source, repo],
                    env=local_only).check_returncode()
                run(program, repo, ["repack", "-dq"], env=local_only).check_returncode()
                run(program, repo, ["prune"], env=local_only).check_returncode()
        if case == "repack-geometric-midx-advertise":
            for repo in (ref, ngit):
                run(GIT, repo, ["hash-object", "-w", "--stdin"],
                    b"additional object for geometric repack\n").check_returncode()
        if case == "repack-filter-no-server-list":
            for repo in (ref, ngit):
                Path(repo, ".git", "objects", "info", "packs").unlink()
        if case.startswith("server-info-"):
            prepare_server_packs(ref, case)
            prepare_server_packs(ngit, case)
        if case.startswith("graph-"):
            prepare_graph(ref, case)
            prepare_graph(ngit, case)
            shutil.copyfile(Path(ref, ".git", "index"), Path(ngit, ".git", "index"))
        if case in ("midx-repack-keep-cruft", "maintenance-incremental-keep-cruft"):
            for repo in (ref, ngit):
                run(GIT, repo, ["hash-object", "-w", "--stdin"],
                    b"an unreachable object outside the main pack").check_returncode()
                run(GIT, repo, ["repack", "--cruft", "-d", "-q"]).check_returncode()
                packs = Path(repo, ".git", "objects", "pack")
                assert len(list(packs.glob("*.mtimes"))) == 1
                assert len(list(packs.glob("*.pack"))) == 2
                run(GIT, repo, ["multi-pack-index", "write"]).check_returncode()
        if case in ("midx-tied-pack-discovery", "midx-repack-tied-pack-discovery",
                    "midx-repack-advertise-order"):
            blob = (bytes(range(100)) + b"pairs for test 0") * 40
            size = len(blob)
            entry = bytearray([0xb0 | (size & 15)])
            size >>= 4
            while size:
                entry.append((size & 127) | (128 if size >> 7 else 0))
                size >>= 7
            for level in (0, 1, 2, 6, 9):
                body = b"PACK" + struct.pack(">II", 2, 1) + entry + zlib.compress(blob, level)
                pack_input = body + hashlib.sha1(body).digest()
                for repo in (ref, ngit):
                    run(GIT, repo, ["index-pack", "--stdin"], pack_input).check_returncode()
            for repo in (ref, ngit):
                for path in Path(repo, ".git", "objects", "pack").glob("*"):
                    os.utime(path, (1234, 1234))
        if case.startswith("midx-corrupt-fanout-") or case == "midx-corrupt-pack-id":
            chunk = b"OOFF" if case == "midx-corrupt-pack-id" else b"OIDF"
            for repo in (ref, ngit):
                run(GIT, repo, ["multi-pack-index", "write"]).check_returncode()
                if case == "midx-corrupt-fanout-graph":
                    run(GIT, repo, ["commit-graph", "write", "--reachable"]).check_returncode()
                path = Path(repo, ".git", "objects", "pack", "multi-pack-index")
                data = bytearray(path.read_bytes())
                at = next(int.from_bytes(data[i + 4:i + 12], "big")
                          for i in range(12, 12 + 12 * data[6], 12) if data[i:i + 4] == chunk)
                data[at:at + 4] = (400).to_bytes(4, "big")
                path.chmod(0o644)
                path.write_bytes(data)
                if case.endswith("-loose"):
                    packdir = path.parent
                    saved = Path(repo, "saved-packs")
                    packdir.rename(saved)
                    packdir.mkdir()
                    for packfile in sorted(saved.glob("*.pack")):
                        run(GIT, repo, ["unpack-objects", "-q"], packfile.read_bytes()).check_returncode()
                    packdir.rmdir()
                    saved.rename(packdir)
        if case == "gc-damaged-parent-loosening":
            dated = dict(ENV, GIT_AUTHOR_DATE="@1700000100 +0000",
                         GIT_COMMITTER_DATE="@1700000100 +0000")
            for repo in (ref, ngit):
                shutil.rmtree(repo)
                Path(repo).mkdir()
                run(GIT, repo, ["init", "-q", "-b", "main"]).check_returncode()
                run(GIT, repo, ["config", "core.logAllRefUpdates", "false"]).check_returncode()
                for name in ("original", "middle", "tip"):
                    run(GIT, repo, ["-c", "maintenance.auto=false", "commit", "--allow-empty",
                                    "-qm", name], env=dated).check_returncode()
                run(GIT, repo, ["repack", "-adq"]).check_returncode()
                run(GIT, repo, ["commit-graph", "write", "--reachable"]).check_returncode()
                middle = run(GIT, repo, ["rev-parse", "HEAD~1"])
                middle.check_returncode()
                parent = bytes.fromhex(middle.stdout.decode().strip())
                path = Path(repo, ".git", "objects", "info", "commit-graph")
                data = bytearray(path.read_bytes())
                data[data.index(parent) + len(parent) - 1] ^= 1
                path.chmod(0o644)
                path.write_bytes(data)
                for pack_path in Path(repo, ".git", "objects", "pack").glob("*.pack"):
                    os.utime(pack_path, (1600002000, 1600002000))
        if case == "repack-bitmap-includes-kept":
            dated = dict(ENV, GIT_AUTHOR_DATE="@1600003000 +0000",
                         GIT_COMMITTER_DATE="@1600003000 +0000")
            for repo in (ref, ngit):
                shutil.rmtree(repo)
                Path(repo).mkdir()
                run(GIT, repo, ["init", "-q", "-b", "main"]).check_returncode()
                run(GIT, repo, ["-c", "maintenance.auto=false", "commit", "--allow-empty",
                                "-qm", "kept bitmap root"], env=dated).check_returncode()
                run(GIT, repo, ["repack", "-adq"]).check_returncode()
                packdir = Path(repo, ".git", "objects", "pack")
                next(packdir.glob("*.pack")).with_suffix(".keep").touch()
        if case == "midx-expire-cruft-duplicate":
            for repo in (ref, ngit):
                packdir = Path(repo, ".git", "objects", "pack")
                duplicate = "pack-" + "1" * 40
                for extension in (".pack", ".idx"):
                    shutil.copyfile(packdir / (commit_pack[:-5] + extension),
                                    packdir / (duplicate + extension))
                (packdir / (duplicate + ".mtimes")).touch()
                run(GIT, repo, ["multi-pack-index", "write",
                                "--preferred-pack=" + commit_pack[:-5] + ".idx"]).check_returncode()
        if case == "midx-bitmap-unknown-preferred-order":
            for repo in (ref, ngit):
                packdir = Path(repo, ".git", "objects", "pack")
                for i, packfile in enumerate(reversed(sorted(packdir.glob("*.pack")))):
                    os.utime(packfile, (1600000400 + i, 1600000400 + i))
        if case == "midx-bitmap-date-ties":
            tied = dict(ENV, GIT_AUTHOR_DATE="@1600000600 +0000",
                        GIT_COMMITTER_DATE="@1600000600 +0000")
            later = dict(tied, GIT_AUTHOR_DATE="@1600000700 +0000",
                         GIT_COMMITTER_DATE="@1600000700 +0000")
            first = run(GIT, ref, ["commit-tree", "HEAD^{tree}", "-p", "HEAD"], b"first\n", tied)
            first.check_returncode()
            side = run(GIT, ref, ["commit-tree", "HEAD^{tree}", "-p", "HEAD"], b"side\n", tied)
            side.check_returncode()
            tip = run(GIT, ref, ["commit-tree", "HEAD^{tree}", "-p", first.stdout.decode().strip()],
                      b"tip\n", later)
            tip.check_returncode()
            run(GIT, ref, ["update-ref", "refs/heads/main", tip.stdout.decode().strip()]).check_returncode()
            run(GIT, ref, ["update-ref", "refs/heads/side", side.stdout.decode().strip()]).check_returncode()
            run(GIT, ref, ["repack", "-adq"]).check_returncode()
            shutil.rmtree(ngit)
            shutil.copytree(ref, ngit)
        if case == "midx-repack-empty-batch":
            shutil.rmtree(Path(ref, ".git"))
            run(GIT, ref, ["init", "-q"]).check_returncode()
            common = run(GIT, ref, ["hash-object", "-w", "--stdin"], b"pattern\n" * 128)
            common.check_returncode()
            other = run(GIT, ref, ["hash-object", "-w", "--stdin"], b"other input")
            other.check_returncode()
            for level in ("0", "9"):
                run(GIT, ref, ["-c", "pack.compression=" + level, "pack-objects",
                                "--no-reuse-object", ".git/objects/pack/pack"],
                    common.stdout).check_returncode()
            preferred = run(GIT, ref, ["pack-objects", ".git/objects/pack/pack"],
                            common.stdout + other.stdout)
            preferred.check_returncode()
            name = "pack-" + preferred.stdout.decode().strip() + ".idx"
            run(GIT, ref, ["multi-pack-index", "write", "--preferred-pack=" + name]).check_returncode()
            shutil.rmtree(Path(ngit, ".git"))
            shutil.copytree(Path(ref, ".git"), Path(ngit, ".git"))
        if case == "midx-repack-delta-order":
            data = b"".join(hashlib.sha256(bytes([i])).digest() for i in range(128))
            for repo in (ref, ngit):
                base_object = run(GIT, repo, ["hash-object", "-w", "--stdin"], data)
                base_object.check_returncode()
                target = run(GIT, repo, ["hash-object", "-w", "--stdin"], data + b"related\n")
                target.check_returncode()
                run(GIT, repo, ["-c", "pack.compression=1", "pack-objects", "--delta-base-offset",
                                ".git/objects/pack/pack"], base_object.stdout + target.stdout).check_returncode()
                run(GIT, repo, ["multi-pack-index", "write"]).check_returncode()
        if case in ("repack-force-delta-limit", "repack-depth-zero"):
            for repo in (ref, ngit):
                Path(repo, "d").mkdir()
                for name, content in (("hé", b"q" * 75), ("b c", b"q" * 75 + b"z" * 25),
                                      ("d/f", b"q" * 50)):
                    Path(repo, name).write_bytes(content)
                run(GIT, repo, ["add", "-A"]).check_returncode()
                date = "@1600000200 +0000"
                run(GIT, repo, ["commit", "-qm", "delta size boundary"],
                    env=dict(ENV, GIT_AUTHOR_DATE=date, GIT_COMMITTER_DATE=date)).check_returncode()
                run(GIT, repo, ["repack", "-adq"]).check_returncode()
                if case == "repack-depth-zero":
                    run(GIT, repo, ["multi-pack-index", "write"]).check_returncode()
            shutil.copyfile(Path(ref, ".git", "index"), Path(ngit, ".git", "index"))
        if case in ("gc-aggressive-deltas", "repack-island-retained-order", "repack-force-full",
                    "repack-recompress-full", "repack-recompress-cruft"):
            blob = b"".join(hashlib.sha256(bytes([i])).digest() for i in range(64))
            for repo in (ref, ngit):
                for i in range(4):
                    Path(repo, "subdirectory").mkdir(exist_ok=True)
                    Path(repo, "subdirectory", "delta candidate").write_bytes(
                        blob[:256] + bytes([65 + i]) * 64 + blob[256:])
                    Path(repo, "another candidate").write_bytes(blob + bytes([65 + i]) * 32)
                    run(GIT, repo, ["add", "-A"]).check_returncode()
                    date = f"@160000010{i} +0000"
                    run(GIT, repo, ["commit", "-qm", "delta source"],
                        env=dict(ENV, GIT_AUTHOR_DATE=date, GIT_COMMITTER_DATE=date)).check_returncode()
                run(GIT, repo, ["repack", "-adq"]).check_returncode()
                if case in ("repack-island-retained-order", "repack-force-full"):
                    run(GIT, repo, ["gc", "--aggressive", "--quiet"]).check_returncode()
            shutil.copyfile(Path(ref, ".git", "index"), Path(ngit, ".git", "index"))
        if case in ("midx-preferred-noop", "midx-bitmap-keep", "midx-bitmap-upgrade",
                    "midx-expire-bitmap-noop", "midx-repack-oid-order"):
            opts = ["--bitmap"] if case in ("midx-bitmap-keep", "midx-expire-bitmap-noop") else []
            run(GIT, ref, ["multi-pack-index", "write", *opts]).check_returncode()
            run(GIT, ngit, ["multi-pack-index", "write", *opts]).check_returncode()
        if case in ("maint-strategy-unscheduled", "maint-schedule-hourly"):
            for repo in (ref, ngit):
                run(GIT, repo, ["config", "maintenance.strategy", "incremental"]).check_returncode()
        if case in ("maint-auto-pack-refs-at-limit", "maint-auto-pack-refs-below-limit"):
            count = 15 if case == "maint-auto-pack-refs-at-limit" else 14
            refs = b"".join(f"create refs/heads/ref-{i} ".encode() + head + b"\n"
                            for i in range(count))
            for repo in (ref, ngit):
                run(GIT, repo, ["update-ref", "--stdin"], refs).check_returncode()
        if case in ("maint-auto-repack-unindexed", "maint-repack-positive-threshold"):
            for repo in (ref, ngit):
                shutil.rmtree(Path(repo, ".git"))
                run(GIT, repo, ["init", "-q"]).check_returncode()
                run(GIT, repo, ["config", "maintenance.incremental-repack.auto",
                                "1"]).check_returncode()
                for i, blob in enumerate((b"abc", b"a larger independent pack for the automatic batching test")):
                    oid = run(GIT, repo, ["hash-object", "-w", "--stdin"], blob)
                    oid.check_returncode()
                    made = run(GIT, repo, ["pack-objects", "-q", ".git/objects/pack/pack"], oid.stdout)
                    made.check_returncode()
                    path = Path(repo, ".git", "objects", "pack",
                                "pack-" + made.stdout.strip().decode() + ".pack")
                    stamp = 1600000000 + i
                    os.utime(path, (stamp, stamp))
        if case == "maint-auto-all-packs-indexed":
            for repo in (ref, ngit):
                run(GIT, repo, ["pack-objects", ".git/objects/pack/pack"],
                    head + b"\n").check_returncode()
                run(GIT, repo, ["multi-pack-index", "write",
                                "--preferred-pack=" + commit_pack]).check_returncode()
                run(GIT, repo, ["config", "maintenance.incremental-repack.auto",
                                "1"]).check_returncode()
        if case == "unpack-cruft-object":
            for repo in (ref, ngit):
                run(GIT, repo, ["hash-object", "-w", "--stdin"], b"abc").check_returncode()
                run(GIT, repo, ["repack", "--cruft", "-d", "-q"]).check_returncode()
                assert list(Path(repo, ".git", "objects", "pack").glob("*.mtimes"))
        if case == "verify-pack-missing-idx":
            for repo in (ref, ngit):
                packdir = Path(repo, ".git", "objects", "pack")
                shutil.copyfile(packdir / commit_pack, packdir / "only.pack")
        if case.startswith("pack-objects-sparse-alias") or case == "pack-objects-full-alias":
            for repo in (ref, ngit):
                (Path(repo) / "nested").mkdir()
                for i, name in enumerate(("nested/source", "alias")):
                    Path(repo, name).write_bytes(b"same content\n")
                    date = f"@160000020{i} +0000"
                    dated = dict(ENV, GIT_AUTHOR_DATE=date, GIT_COMMITTER_DATE=date)
                    run(GIT, repo, ["add", name]).check_returncode()
                    run(GIT, repo, ["commit", "-qm", name], env=dated).check_returncode()
            shutil.copyfile(Path(ref, ".git", "index"), Path(ngit, ".git", "index"))
        if case == "pack-objects-excluded-history":
            for repo in (ref, ngit):
                for index, content in enumerate((b"earlier\n", b"boundary\n", b"earlier\n")):
                    Path(repo, "boundary").write_bytes(content)
                    run(GIT, repo, ["add", "boundary"]).check_returncode()
                    date = f"@160000010{index} +0000"
                    dated = dict(ENV, GIT_AUTHOR_DATE=date, GIT_COMMITTER_DATE=date)
                    run(GIT, repo, ["commit", "-qm", "boundary %d" % index],
                        env=dated).check_returncode()
            shutil.copyfile(Path(ref, ".git", "index"), Path(ngit, ".git", "index"))
        if case == "index-pack-stdin-existing-index":
            for repo in (ref, ngit):
                idx = Path(repo, ".git", "objects", "pack", idxname)
                os.utime(idx, (1600002000, 1600002000))
        if case == "count-objects-midx-companions":
            for repo in (ref, ngit):
                packdir = Path(repo, ".git", "objects", "pack")
                run(GIT, repo, ["multi-pack-index", "write", "--bitmap"]).check_returncode()
                (packdir / "multi-pack-index-local.rev").touch()
                (packdir / "multi-pack-index-local.lock").touch()
        if case == "pack-objects-unpacked-duplicate":
            for repo in (ref, ngit):
                obj = run(GIT, repo, ["cat-file", "commit", "HEAD"])
                obj.check_returncode()
                run(GIT, repo, ["hash-object", "-w", "-t", "commit", "--stdin"],
                    obj.stdout).check_returncode()
        if case == "maint-loose-delta":
            for repo in (ref, ngit):
                payload = b"".join(f"sample line {i:03d}\n".encode() for i in range(120))
                for size in (700, 1100, 1700):
                    run(GIT, repo, ["hash-object", "-w", "--stdin"], payload[:size]).check_returncode()
        if case == "repack-island-layout":
            for repo in (ref, ngit):
                run(GIT, repo, ["repack", "-adq"]).check_returncode()
                run(GIT, repo, ["prune", "--expire=now"]).check_returncode()
        if case == "midx-repack-damaged":
            for repo in (ref, ngit):
                run(GIT, repo, ["multi-pack-index", "write"]).check_returncode()
                midx = Path(repo, ".git", "objects", "pack", "multi-pack-index")
                data = bytearray(midx.read_bytes())
                fanout = int.from_bytes(data[28:36], "big")
                struct.pack_into(">I", data, fanout, 0x7FFFFFFF)
                midx.chmod(0o644)
                midx.write_bytes(data)
        if case == "index-pack-stdin-existing-output":
            for repo in (ref, ngit):
                Path(repo, "present.pack").write_bytes(b"existing pack file")
        if case.startswith("index-pack-output-"):
            for repo in (ref, ngit):
                Path(repo, "source.pack").write_bytes(pack)
                Path(repo, "unnamed").write_bytes(pack)
        if case == "index-pack-keep-existing":
            for repo in (ref, ngit):
                run(GIT, repo, ["index-pack", "--stdin", "--keep=existing"],
                    command_inputs[case]).check_returncode()
        if case in ("index-pack-prefix", "index-pack-short-trailer", "index-pack-extra-bytes",
                    "index-pack-limit-trailer", "index-pack-limit-corrupt",
                    "index-pack-strict-missing", "index-pack-strict-malformed",
                    "index-pack-version-3", "index-pack-bad-version", "index-pack-no-entry",
                    "index-pack-bad-type"):
            for repo in (ref, ngit):
                Path(repo, ".git", "objects", "pack", "truncated.pack").write_bytes(command_inputs[case])
        if case == "midx-bitmap-incomplete":
            for repo in (ref, ngit):
                root = run(GIT, repo, ["rev-parse", "HEAD"]).stdout
                packed = run(GIT, repo, ["pack-objects", ".git/objects/pack/partial"], root)
                packed.check_returncode()
                command_inputs[case] = b"partial-" + packed.stdout.strip() + b".idx\n"
        if case == "repack-midx-before-expire":
            for repo in (ref, ngit):
                run(GIT, repo, ["repack", "-adq"]).check_returncode()
                run(GIT, repo, ["prune", "--expire=now"]).check_returncode()
        args = command[1:]
        args = [a.replace("<pack-size>", str(len(pack)))
                 .replace("<dir>", "no-such-objects")
                 .replace("<missing-dir>", "missing-output-folder")
                 .replace("<pack>", packname[:-5])
                 .replace("<pack-id>", "missing-pack")
                 .replace("<valid-pack>", idxname)
                 .replace("<index-file>", "manual.idx")
                 .replace("<pack-file>", os.path.join(".git", "objects", "pack", packname))
                 for a in args]
        args = [a.replace("--object-dir=no-such-objects",
                          "--object-dir=" + os.path.join(ref, ".git", "objects"))
                if a == "--object-dir=no-such-objects" else a for a in args]
        ngit_args = [a.replace("--object-dir=" + os.path.join(ref, ".git", "objects"),
                               "--object-dir=" + os.path.join(ngit, ".git", "objects"))
                     for a in args]
        if command[0] == "multi-pack-index" and args and args[0].startswith("--object-dir="):
            args = ["--object-dir=" + os.path.join(ref, ".git", "objects")] + args[1:]
            ngit_args = ["--object-dir=" + os.path.join(ngit, ".git", "objects")] + args[1:]
        if command[0] == "maintenance" and len(command) > 1 and command[1] in ("start", "stop"):
            if case != "maintenance-invalid-scheduler":
                continue
        executed += 1
        if case == "graph-replace-empty":
            data = b""
        elif case == "graph-pack-invalid-revision":
            data = b"--all\n"
        elif case in ("pack-objects-excluded-history", "pack-objects-sparse-alias",
                      "pack-objects-full-alias"):
            data = b"HEAD\n^HEAD~1\n"
        elif case in ("graph-pack-with-unknown-chunk", "graph-pack-bad-signature",
                      "graph-pack-missing-tree", "graph-pack-invalid-parent"):
            data = head + b"\n"
        elif "--stdin-packs" in args:
            data = (idxname + "\n").encode()
        elif "--stdin-commits" in args:
            data = head + b"\n"
        elif case in command_inputs:
            data = command_inputs[case]
        elif case == "index-pack-stdin-existing-index":
            data = pack
        elif command[0] in ("show-index", "unpack-objects"):
            data = (sha_index if command[0] == "show-index" and
                    any("sha256" in arg for arg in args) else index) if command[0] == "show-index" else pack
        elif command[0] == "index-pack" and "--stdin" in args:
            data = pack
        else:
            data = b""
        ref_env = dict(ENV, GIT_CONFIG_GLOBAL=os.path.join(ref, "global-config"))
        ngit_env = dict(ENV, GIT_CONFIG_GLOBAL=os.path.join(ngit, "global-config"))
        if case == "maintenance-07":
            run(GIT, ref, ["maintenance", "register"], env=ref_env)
            run(NGIT, ngit, ["maintenance", "register"], env=ngit_env)
        if case == "maintenance-invalid-scheduler":
            fake = Path(outer, "scheduler-block")
            fake.mkdir()
            for name in ("systemctl", "crontab", "launchctl", "schtasks"):
                binary = fake / name
                binary.write_text("#!/bin/sh\nexit 42\n", encoding="utf-8")
                binary.chmod(0o755)
            for env in (ref_env, ngit_env):
                env["PATH"] = str(fake) + os.pathsep + env["PATH"]
        a = run(GIT, ref, [command[0]] + args, data, ref_env)
        b = run(NGIT, ngit, [command[0]] + ngit_args, data, ngit_env)
        ref_state = state(ref)
        ngit_state = state(ngit)
        if case == "midx-missing-object-dir":
            a.stderr = a.stderr.replace(os.fsencode(ref), b"<repo>")
            b.stderr = b.stderr.replace(os.fsencode(ngit), b"<repo>")
        if case in ("repack-incomplete-pack-bitmap", "index-pack-limit-stdin",
                    "gc-damaged-parent-loosening"):
            # Temporary names differ by process. Compare the staged bytes too.
            def normalize_staging(files, objects):
                names = []
                bitmap = {}
                for name, kind, data in files:
                    directory, basename = os.path.split(name)
                    if directory == ".git/objects/pack":
                        if basename.startswith(".tmp-"):
                            basename = "staged" + os.path.splitext(basename)[1]
                            bitmap[basename] = data
                            continue
                        if basename.startswith("tmp_idx_"):
                            bitmap["staged.idx"] = data
                            continue
                        if basename.startswith("tmp_pack_"):
                            basename = "staged.input"
                    names.append((os.path.join(directory, basename), kind, data))
                if bitmap:
                    assert set(bitmap) == {"staged.pack", "staged.idx", "staged.rev"}
                    with tempfile.TemporaryDirectory(dir=outer) as verify:
                        for name, data in bitmap.items():
                            Path(verify, name).write_bytes(data)
                        run(GIT, verify, ["verify-pack", "staged.idx"]).check_returncode()
                        index = run(GIT, verify, ["show-index", "--object-format=sha1"],
                                    bitmap["staged.idx"])
                        index.check_returncode()
                        ids = b"\n".join(sorted(line.split()[1] for line in index.stdout.splitlines()))
                    reverse = bitmap["staged.rev"]
                    assert reverse[-40:-20] == bitmap["staged.pack"][-20:]
                    assert hashlib.sha1(reverse[:-20]).digest() == reverse[-20:]
                    names.append((".git/objects/pack/staged-bitmap-objects", "file", ids))
                return sorted(names), objects
            ref_state = normalize_staging(*ref_state)
            ngit_state = normalize_staging(*ngit_state)
        same = ((a.returncode, a.stdout, a.stderr) == (b.returncode, b.stdout, b.stderr)
                and ref_state == ngit_state)
        if case == "index-pack-stdin-existing-index":
            for repo in (ref, ngit):
                idx = Path(repo, ".git", "objects", "pack", idxname)
                if idx.stat().st_mtime != 1600002000:
                    same = False
                    print("rewritten pack index: " + str(idx), file=sys.stderr)
        if case == "repack-unpack-retiring-cruft":
            paths = [Path(repo, ".git", "objects", oid[:2], oid[2:]) for repo in (ref, ngit)]
            mtimes = [path.stat().st_mtime if path.is_file() else None for path in paths]
            if mtimes != [1600002000, 1600002000]:
                same = False
                print("unpacked modification times: " + repr(mtimes), file=sys.stderr)
        if not same:
            failures += 1
            print("FAIL " + case + " " + repr(command[1:]), file=sys.stderr)
            print("git:  %d %r %r" % (a.returncode, a.stdout[:500], a.stderr[:500]), file=sys.stderr)
            print("ngit: %d %r %r" % (b.returncode, b.stdout[:500], b.stderr[:500]), file=sys.stderr)
            if ref_state != ngit_state:
                ref_files = {item[0]: item for item in ref_state[0]}
                ngit_files = {item[0]: item for item in ngit_state[0]}
                for path in sorted(set(ref_files) | set(ngit_files)):
                    if ref_files.get(path) != ngit_files.get(path):
                        left, right = ref_files.get(path), ngit_files.get(path)
                        left_data = left[2] if left and left[1] == "file" else b""
                        right_data = right[2] if right and right[1] == "file" else b""
                        print("file %s: git=%s ngit=%s" %
                              (path, len(left_data), len(right_data)), file=sys.stderr)
                        if len(left_data) == len(right_data) and left_data != right_data:
                            offset = next(i for i, pair in enumerate(zip(left_data, right_data))
                                          if pair[0] != pair[1])
                            print("first byte difference at %d: git=%s ngit=%s" %
                                  (offset, left_data[offset:offset + 16].hex(),
                                   right_data[offset:offset + 16].hex()), file=sys.stderr)
                print("state files differ: " + repr([x[0] for x in ref_state[0]
                                                       if x not in ngit_state[0]][:8]),
                      file=sys.stderr)
                for item in ref_state[0]:
                    if item[0].endswith("objects/info/packs") and item not in ngit_state[0]:
                        print("git info/packs " + repr(item[2]), file=sys.stderr)
                for item in ngit_state[0]:
                    if item[0].endswith("objects/info/packs") and item not in ref_state[0]:
                        print("ngit info/packs " + repr(item[2]), file=sys.stderr)
                print("object ids: git=%d ngit=%d" %
                      (len(ref_state[1]), len(ngit_state[1])), file=sys.stderr)
    scheduler = subprocess.run(["python3", "/tmp/reap.py", "sh",
                                str(ROOT / "test/maintenance-scheduler.sh")],
                               env=ENV, capture_output=True, timeout=60)
    if scheduler.returncode:
        failures += 1
        print("FAIL maintenance-start-stop-fake-scheduler", file=sys.stderr)
        print(scheduler.stdout.decode(errors="replace")[:180], file=sys.stderr)
        print(scheduler.stderr.decode(errors="replace")[:180], file=sys.stderr)
    print("packs-manual-cases: %d hand cases, %d differences in command results or published files"
          % (executed + 2, failures))
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
