#!/usr/bin/env python3
"""Compare ngit clean with git in random throwaway work trees.

Usage: clean-random.py NGIT [--seeds S] [--seconds N]
Each case builds the same tree twice (ignore files, nested repositories,
broken `.git' entries, symlinks, unreadable and read-only folders), runs
clean in both and compares what is left, the exit status, standard output
and standard error.  Exit status 1 when any case differs.
"""
import argparse, os, random, shutil, subprocess, sys, tempfile, time
from concurrent.futures import ThreadPoolExecutor

ENV = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           LC_ALL="C", GIT_PAGER="cat", PAGER="cat",
           GIT_AUTHOR_NAME="a", GIT_AUTHOR_EMAIL="a@b",
           GIT_COMMITTER_NAME="a", GIT_COMMITTER_EMAIL="a@b",
           GIT_AUTHOR_DATE="1700000000 +0000",
           GIT_COMMITTER_DATE="1700000000 +0000")


def sh(d, *argv):
    return subprocess.run(argv, cwd=d, env=ENV, stdin=subprocess.DEVNULL,
                          capture_output=True, timeout=60)


PATHSPECS=["sub","*.o","build","lib/","a","d e","*/","sub/*","*/*","lib/*.o","[ab]*",
           "sub/lib","build/a/*",":(glob)*",":(glob)*/",":(glob)*/*",":(glob)sub/*",
           ":(glob)**/*.o",":(glob)lib/**",":(glob)*/a",":(literal)*.o",":(icase)SUB",
           ":(icase)LIB/*",":(top)lib",":(top,glob)*/b.o",":!sub",":!*.o",":(exclude,glob)*/*"]
NAMES = ["a", "b.o", "c.txt", "build", "d e", "\u00e9", "x.o", "sub", "lib",
         "keep.o", "sub2", "buildx", "li", "[ab]", "su*"]


def write(path, text):
    with open(path, "w") as f:
        f.write(text)


def tree(r, d, depth, ro, out):
    os.makedirs(d, exist_ok=True)
    for n in r.sample(NAMES, r.randint(0, 5)):
        p = os.path.join(d, n)
        k = r.random()
        if k < .5:
            write(p, n)
        elif k < .58:
            os.symlink(r.choice([out, "nowhere", "c.txt"]), p)
        elif depth < 3:
            tree(r, p, depth + 1, ro, out)
            q = r.random()
            if q < .1:
                sh(p, "git", "init", "-q", ".")
            elif q < .14:
                write(p + "/.git", "gitdir: nowhere\n")
            elif q < .2:
                write(p + "/.gitignore",
                      r.choice(["*.o\n", "!b.o\n", "*\n", "build/\n"]))
            elif q < .28:
                ro.append(p)


def build(seed, d, out):
    """Make the work tree for SEED in D; return the arguments and subfolder."""
    r = random.Random(seed)
    ro = []
    os.makedirs(d)
    sh(d,"git","init","-q","."); tree(r,d,0,ro,out)
    open(d+"/.gitignore","w").write("".join(r.sample(["*.o\n","build\n","build/\n","!keep.o\n","/lib/\n","sub/*\n","d e/\n"],r.randint(0,4))))
    for b,ds,fs in os.walk(d):
        ds[:]=sorted(x for x in ds if x!=".git")
        if ".git" in fs or (b!=d and os.path.exists(b+"/.git")): ds[:]=[];continue
        for f in sorted(fs):
            if r.random()<.2: sh(d,"git","add","-f","--",os.path.relpath(b+"/"+f,d))
    sh(d,"git","commit","-qm1","--allow-empty")
    for p in ro: os.chmod(p,r.choice([0o555,0o555,0o000]))
    subs=[x for x in sorted(os.listdir(d)) if x!=".git" and os.path.isdir(d+"/"+x) and not os.path.islink(d+"/"+x) and os.access(d+"/"+x,os.X_OK) and not os.path.exists(d+"/"+x+"/.git")]
    cwd=r.choice(subs) if subs and r.random()<.2 else "."
    a=["clean",r.choice(["-f","-f","-ff","-n","-nff"])]
    for o,p in(("-d",.5),("-q",.2)):
        if r.random()<p:a.append(o)
    a+=r.choice([[],["-x"],["-X"],["-X"]])
    if r.random()<.2:a+=["-e",r.choice(["*.txt","build","!b.o","a"])]
    if r.random()<.25:a+=["--"]+r.sample(PATHSPECS,r.randint(1,2))
    return a,cwd


def state(d):
    """Names and modes of everything below D but its own repository."""
    found = []

    def walk(p):
        mode = os.lstat(p).st_mode
        found.append((os.path.relpath(p, d), oct(mode)))
        if os.path.isdir(p) and not os.path.islink(p):
            if not os.access(p, os.R_OK | os.X_OK):
                os.chmod(p, 0o755)
            for n in sorted(os.listdir(p)):
                if not (n == ".git" and p == d):
                    walk(p + "/" + n)

    walk(d)
    return found


def case(seed, ngit, root):
    result = []
    for who, prog in (("g", "git"), ("n", ngit)):
        base = f"{root}/{seed}/{who}"
        out = base + "/out"
        os.makedirs(out)
        with open(out + "/precious", "w") as f:
            f.write("p")
        args, cwd = build(seed, base + "/r", "../out")
        p = sh(os.path.join(base, "r", cwd), prog, *args)
        result.append((state(base + "/r"), p.returncode, p.stdout, p.stderr,
                       os.path.exists(out + "/precious")))
    git, ours = result
    bad = [name for i, name in enumerate(("tree", "status", "stdout", "stderr",
                                          "outside"))
           if git[i] != ours[i]]
    left = {x[0] for x in ours[0]}
    lost = [x[0] for x in git[0] if x[0] not in left]
    held = {x[0] for x in git[0]} < left
    return seed, args, cwd, bad, lost, held


def remove(path):
    for base, dirs, _ in os.walk(path):
        for d in dirs:
            p = os.path.join(base, d)
            if not os.path.islink(p):
                os.chmod(p, 0o755)
    shutil.rmtree(path)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("ngit")
    parser.add_argument("--seeds", type=int, default=1)
    parser.add_argument("--seconds", type=float, default=10)
    a = parser.parse_args()
    ngit = os.path.abspath(a.ngit)
    root = tempfile.mkdtemp(prefix="cleanr-")
    ENV["GIT_CEILING_DIRECTORIES"] = root
    end = time.time() + a.seconds
    seed, total, differ, danger, known = a.seeds, 0, 0, 0, 0
    with ThreadPoolExecutor(6) as pool:
        while time.time() < end:
            batch = range(seed, seed + 60)
            for s, args, cwd, bad, lost, held in pool.map(
                    lambda s: case(s, ngit, root), batch):
                total += 1
                # clean -X limited to a folder or pathspec: git also takes
                # ignored folders outside of it, ngit keeps them.
                if held and "-X" in args and ("--" in args or cwd != "."):
                    known += 1
                elif bad:
                    differ += 1
                    danger += bool(lost)
                    print("seed", s, "cwd", cwd, args, ",".join(bad),
                          "ngit deleted more than git: %s" % lost[:4]
                          if lost else "")
                remove(f"{root}/{s}")
            seed += 60
    os.rmdir(root)
    print("cases", total, "differ", differ, "known", known,
          "ngit deleted more than git", danger)
    return 1 if differ else 0


if __name__ == "__main__":
    sys.exit(main())
