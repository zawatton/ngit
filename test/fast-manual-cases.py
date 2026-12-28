#!/usr/bin/env python3
"""Sixty differential cases from the fast-export/import command synopses."""
import os, shutil, subprocess, sys

NGIT, GIT = sys.argv[1:3]
ENV = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           LC_ALL="C", GIT_AUTHOR_NAME="A", GIT_AUTHOR_EMAIL="a@x",
           GIT_COMMITTER_NAME="C", GIT_COMMITTER_EMAIL="c@x",
           GIT_AUTHOR_DATE="1700000000 +0000", GIT_COMMITTER_DATE="1700000000 +0000",
           NGIT_NO_IMAGE="1")
ROOT = os.getcwd()

def run(args, cwd, data=None):
    return subprocess.run(args, cwd=cwd, env=ENV, input=data, capture_output=True, timeout=45)

def must(p):
    if p.returncode: raise RuntimeError(p.stderr.decode("utf-8", "replace"))

def snapshot(path):
    result = {}
    for base, dirs, files in os.walk(path):
        dirs[:] = [d for d in dirs if d != ".git"]
        for name in files:
            full = os.path.join(base, name)
            rel = os.path.relpath(full, path)
            result[rel] = open(full, "rb").read()
    return result

source = os.path.join(ROOT, "source")
os.mkdir(source)
must(run([GIT, "init", "-q", "-b", "main"], source))
os.mkdir(os.path.join(source, "d"))
open(os.path.join(source, "a"), "wb").write(b"one\n")
open(os.path.join(source, "d", "b"), "wb").write(b"nested\n")
must(run([GIT, "-C", source, "add", "-A"], ROOT))
must(run([GIT, "-C", source, "commit", "-qm", "first"], ROOT))
open(os.path.join(source, "a"), "wb").write(b"two\n")
must(run([GIT, "-C", source, "add", "-A"], ROOT))
must(run([GIT, "-C", source, "commit", "-qm", "second"], ROOT))
must(run([GIT, "-C", source, "tag", "light"], ROOT))
must(run([GIT, "-C", source, "-c", "user.name=A", "-c", "user.email=a@x",
          "tag", "-a", "annotated", "-m", "tag"], ROOT))
marks = run([GIT, "-C", source, "fast-export", "--all", "--export-marks=marks.in"], ROOT)
must(marks)
stream = marks.stdout

exports = [
    ("E01", []), ("E02", ["HEAD"]), ("E03", ["--all"]),
    ("E04", ["--all", "--no-data"]), ("E05", ["--all", "--data"]),
    ("E06", ["--all", "--full-tree"]), ("E07", ["--all", "--show-original-ids"]),
    ("E08", ["--all", "--mark-tags"]), ("E09", ["--all", "--use-done-feature"]),
    ("E10", ["--all", "--signed-tags=warn"]), ("E11", ["--all", "--signed-tags=strip"]),
    ("E12", ["--all", "--signed-tags=abort"]),
    ("E13", ["--all", "--tag-of-filtered-object=drop"]),
    ("E14", ["--all", "--tag-of-filtered-object=rewrite"]),
    ("E15", ["--all", "--tag-of-filtered-object=abort"]),
    ("E16", ["--all", "--reencode=yes"]), ("E17", ["--all", "--reencode=no"]),
    ("E18", ["--all", "--export-marks=marks.out"]),
    ("E19", ["--all", "--import-marks=marks.in"]),
    ("E20", ["--all", "--import-marks-if-exists=absent"]),
    ("E21", ["--all", "--refspec=refs/heads/main:refs/heads/copy"]),
    ("E22", ["--all", "--anonymize"]),
    ("E23", ["--all", "--anonymize", "--anonymize-map=a:renamed"]),
    ("E24", ["--all", "--progress=1"]), ("E25", ["--all", "--no-progress"]),
    ("E26", ["--reference-excluded-parents", "HEAD^..HEAD"]),
    ("E27", ["--all", "--", "a"]), ("E28", ["--all", "--", "d/b"]),
    ("E29", ["HEAD^..HEAD"]), ("E30", ["--all", "--no-anonymize"]),
    ("E31", ["--all", "--no-show-original-ids"]), ("E32", ["--all", "--no-mark-tags"]),
    ("E33", ["--all", "--no-signed-tags"]),
    ("E34", ["--all", "--no-tag-of-filtered-object"]),
    ("E35", ["--all", "--fake-missing-tagger"]),
    ("E36", ["--all", "--show-original-i"]), ("E37", ["--all", "--no-r"]),
    ("E38", ["--all", "--bogus"]), ("E39", ["--export-marks"]),
    ("E40", ["--all", "--refspec"]),
]

imports = [
    ("I01", [], stream), ("I02", ["--quiet"], stream), ("I03", ["-q"], stream),
    ("I04", ["--stats"], stream), ("I05", ["--force"], stream),
    ("I06", ["--max-pack-size=1m"], stream), ("I07", ["--max-pack-size", "1m"], stream),
    ("I08", ["--big-file-threshold=10"], stream), ("I09", ["--depth=10"], stream),
    ("I10", ["--active-branches=4"], stream), ("I11", ["--date-format=raw"], stream),
    ("I12", ["--export-marks=marks.out"], stream),
    ("I13", ["--import-marks-if-exists=absent"], stream),
    ("I14", ["--export-pack-edges=edges"], stream),
    ("I15", ["--allow-unsafe-features"], b"feature done\n"),
    ("I16", [], b""), ("I17", ["--bogus"], stream),
    ("I18", ["--max-pack-size"], stream), ("I19", ["--export-marks"], stream),
    ("I20", ["--import-marks=absent"], stream),
    ("I21", ["--export-marks=missing/out"], stream),
    ("I22", [], stream + b"get-mark :1\n"),
    ("I23", [], stream + b"alias :900 :1\nget-mark :900\n"),
    ("I24", [], b"\n"), ("I25", [], b"unknown-record\n"),
]

failures = []
details = []
def explain(name, gp, np, gsnap=None, nsnap=None):
    parts = []
    if gp.returncode != np.returncode: parts.append("status %s/%s" % (gp.returncode, np.returncode))
    if gp.stdout != np.stdout: parts.append("stdout %r/%r" % (gp.stdout[:100], np.stdout[:100]))
    if gp.stderr != np.stderr: parts.append("stderr %r/%r" % (gp.stderr[:100], np.stderr[:100]))
    if gsnap is not None and gsnap != nsnap:
        keys = sorted(set(gsnap) | set(nsnap))
        key = next(k for k in keys if gsnap.get(k) != nsnap.get(k))
        parts.append("file %s %r/%r" % (key, gsnap.get(key, b"")[:60], nsnap.get(key, b"")[:60]))
    details.append(name + ": " + "; ".join(parts))
for name, args in exports:
    g, n = os.path.join(ROOT, "g"+name), os.path.join(ROOT, "n"+name)
    shutil.copytree(source, g); shutil.copytree(source, n)
    gp = run([GIT, "-C", g, "fast-export"]+args, g)
    np = run([NGIT, "-C", n, "fast-export"]+args, n)
    gsnap, nsnap = snapshot(g), snapshot(n)
    if (gp.returncode, gp.stdout, gp.stderr, gsnap) != (np.returncode, np.stdout, np.stderr, nsnap):
        failures.append(name)
        explain(name, gp, np, gsnap, nsnap)

empty = os.path.join(ROOT, "empty")
os.mkdir(empty); must(run([GIT, "init", "-q"], empty))
for name, args, data in imports:
    g, n = os.path.join(ROOT, "gi"+name), os.path.join(ROOT, "ni"+name)
    shutil.copytree(empty, g); shutil.copytree(empty, n)
    gp = run([GIT, "-C", g, "fast-import"]+args, g, data)
    np = run([NGIT, "-C", n, "fast-import"]+args, n, data)
    gs = run([GIT, "-C", g, "show-ref"], g)
    ns = run([GIT, "-C", n, "show-ref"], n)
    gsnap, nsnap = snapshot(g), snapshot(n)
    if ((gp.returncode, gp.stdout, gp.stderr, gs.returncode, gs.stdout, gs.stderr, gsnap) !=
        (np.returncode, np.stdout, np.stderr, ns.returncode, ns.stdout, ns.stderr, nsnap)):
        failures.append(name)
        explain(name, gp, np, gsnap, nsnap)

print("fast-manual-cases: %d cases, %d differences" % (len(exports)+len(imports), len(failures)))
for name in failures: print("DIFF " + name)
for line in details[:5] + [line for line in details if line.startswith("I")][:5]: print("  " + line)
sys.exit(bool(failures))
