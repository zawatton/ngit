#!/usr/bin/env python3
"""rebasepeer.py NGIT SEED COUNT [WORKERS]: random rebase sequences, ngit against git."""
import os, random, shutil, subprocess, sys, tempfile, collections, re, time, hashlib
from datetime import datetime
from concurrent.futures import ThreadPoolExecutor
NG=os.path.abspath(sys.argv[1]); SEED=int(sys.argv[2]); N=int(sys.argv[3]); W=int(sys.argv[4]) if len(sys.argv)>4 else 4
SHOW=int(os.environ.get("SHOW","0")); CHARS=int(os.environ.get("CHARS","500"))
GIT=shutil.which("git"); TOP=tempfile.mkdtemp(prefix="rebasepeer-")
def env(home):
    e={k:v for k,v in os.environ.items() if not k.startswith("GIT_")}
    e.update(HOME=home,LC_ALL="C",TZ="UTC",GIT_CONFIG_NOSYSTEM="1",GIT_CONFIG_GLOBAL="/dev/null",GIT_AUTHOR_NAME="A",GIT_AUTHOR_EMAIL="a@x",
      GIT_COMMITTER_NAME="C",GIT_COMMITTER_EMAIL="c@x",GIT_COMMITTER_DATE="1700000000 +0000",GIT_EDITOR="true",GIT_TERMINAL_PROMPT="0")
    return e
def run(exe,args,cwd,e):
    try: p=subprocess.run([exe]+args,cwd=cwd,env=e,stdin=subprocess.DEVNULL,capture_output=True,timeout=90); return p.returncode,p.stdout,p.stderr
    except subprocess.TimeoutExpired: return "timeout",b"",b""
def build(r,d,e):
    os.mkdir(d); t=[1600000000]
    def g(*a):
        ee=dict(e); ee["GIT_AUTHOR_DATE"]=ee["GIT_COMMITTER_DATE"]="%d %s"%(t[0],r.choice(["+0000","+0900","-0330"]))
        p=subprocess.run([GIT]+list(a),cwd=d,env=ee,capture_output=True); return p.returncode
    def wr(n,s):
        p=os.path.join(d,n); os.makedirs(os.path.dirname(p),exist_ok=True); open(p,"w").write(s)
    files={"a":["l%d"%i for i in range(12)],"b":["m%d"%i for i in range(8)],"sub/c":["n%d"%i for i in range(8)]}
    def save():
        for n,l in files.items(): wr(n,"\n".join(l)+"\n")
    def commit(k):
        nonlocal files
        t[0]+=r.randrange(1,5000); x=r.random()
        if x<.1: g("commit","-q","--allow-empty","-m","empty %s"%k); return
        n=r.choice(list(files)); l=files[n]
        if x<.65: l[r.randrange(len(l))]="%s-%d%s"%(k,r.randrange(3),r.choice([""," ","\t"]))
        elif x<.75: l.insert(r.randrange(len(l)),"ins %s"%k)
        elif x<.85: files["new%s"%r.choice("xyz")]=["new",str(r.randrange(2))]
        elif x<.92 and len(files)>2: os.unlink(os.path.join(d,n)); del files[n]
        else: m=n+"r"; files[m]=files.pop(n); os.unlink(os.path.join(d,n))
        save(); g("add","-A"); subj=r.choice(["%s change"%k,"%s\n\nbody line\n\nTrailer: x"%k,"fixup! t0 change","squash! t0 change","amend! t0 change\n\nnew text","[tag] %s"%k,"été %s"%k])
        g("commit","-q","-m",subj)
    g("init","-q","-b","main"); save(); g("add","-A"); g("commit","-q","-m","base")
    if r.random()<.3: commit("p")
    base=copy(files); g("switch","-q","-c","topic")
    n=r.randrange(1,6)
    for i in range(n):
        commit("t%d"%i)
        if r.random()<.12: g("branch","-f","mid%d"%i)
        if r.random()<.1:
            keep=copy(files); g("switch","-q","-c","side%d"%i,"HEAD~1"); wr("side%d"%i,"s\n"); g("add","-A"); g("commit","-q","-m","side"); g("switch","-q","topic"); g("merge","-q","--no-edit","side%d"%i); files=keep; files["side%d"%i]=["s"]
    g("switch","-q","main"); files=copy(base)
    for i in range(r.randrange(0,4)): commit("u%d"%i)
    if r.random()<.25: g("cherry-pick","topic~%d"%r.randrange(1,3) if n>1 else "topic"); g("cherry-pick","--abort")
    g("tag","v1"); g("switch","-q","topic"); g("branch","-q","-u","main") if r.random()<.5 else None
    for k,v in [("rebase.backend","apply"),("rebase.autoStash","true"),("rebase.autoSquash","true"),("rebase.stat","true"),("rebase.updateRefs","true"),("rebase.missingCommitsCheck","error"),("rebase.abbreviateCommands","true"),("rebase.rebaseMerges","true"),("merge.conflictStyle",r.choice(["diff3","zdiff3"])),("rerere.enabled","true"),("rebase.forkPoint","false"),("apply.whitespace",r.choice(["fix","error"])),("commit.cleanup","scissors"),("advice.mergeConflict","false")]:
        if r.random()<.07: g("config",k,v)
    x=r.random()
    if x<.12: open(os.path.join(d,"a"),"a").write("dirty\n") if os.path.exists(os.path.join(d,"a")) else None
    elif x<.18: wr("staged","s\n"); g("add","staged")
    elif x<.3: wr(r.choice(["newx","untracked"]),"u\n")
    return n
def copy(f): return {k:list(v) for k,v in f.items()}
def cmds(r):
    o=[]
    P=[(["--apply"],.35),(["--merge"],.12),(["-i"],.12),(["--stat"],.07),(["-n"],.05),(["-q"],.08),(["-v"],.08),(["-f"],.1),(["--no-ff"],.05),(["--signoff"],.1),(["--committer-date-is-author-date"],.08),(["--ignore-date"],.07),(["--ignore-whitespace"],.08),
      (["--whitespace=%s"%r.choice(["fix","strip","nowarn","warn","error","error-all","bogus"])],.08),(["-C%d"%r.randrange(0,5)],.07),(["--empty=%s"%r.choice(["drop","keep","stop","ask","bogus"])],.1),(["--no-keep-empty"],.06),(["--keep-empty"],.04),
      (["--reapply-cherry-picks"],.08),(["--no-reapply-cherry-picks"],.05),(["--autosquash"],.1),(["--no-autosquash"],.04),(["--autostash"],.1),(["--no-autostash"],.04),(["-x",r.choice(["true","false","git log -1 --format=%s >>../xlog","exit 3"])],.09),
      (["--rebase-merges"],.08),(["--rebase-merges=rebase-cousins"],.04),(["--no-rebase-merges"],.03),(["--update-refs"],.08),(["--root"],.05),(["--keep-base"],.05),(["--fork-point"],.04),(["--no-fork-point"],.03),(["-X",r.choice(["ours","theirs","patience","ignore-all-space","bogus"])],.08),(["-s",r.choice(["ort","ours","resolve","recursive","bogus"])],.07),
      (["--rerere-autoupdate"],.04),(["--no-verify"],.03),(["--no-gpg-sign"],.02),(["--reschedule-failed-exec"],.04),(["--allow-empty-message"],.02),(["--onto",r.choice(["main~1","v1","mid0","main...topic"])],.12)]
    for a,p in P:
        if r.random()<p*.8: o+=a
    r.random()
    if "--root" not in o or r.random()<.3: o+=r.choice([["main"],["main"],["main"],["main","topic"],["main~1"],["HEAD~2"],["v1"],[],["nosuch"],["topic"]])
    L=[["rebase"]+o]
    for _ in range(r.randrange(2,7)): L.append(r.choice([["rebase","--continue"],["RESOLVE"],["RESOLVE"],["rebase","--skip"],["rebase","--abort"],["rebase","--quit"],["status"],["rebase","--show-current-patch"],["rebase","--edit-todo"],["RESOLVE-C"],["RESOLVE-C"],["rebase","main"]]))
    return L
def state(d,e):
    out=[]
    for a in (["for-each-ref"],["status","--porcelain=v2","--untracked-files=all"],["ls-files","-s"],["symbolic-ref","HEAD"],["log","-g","--format=%H %gs","HEAD"],["log","--all","--format=%H %an %ae %ad %cn %cd %T %B"],["stash","list"],["diff"]): out.append((" ".join(a),run(GIT,a,d,e)))
    g=os.path.join(d,".git"); fs=[]
    for b,_,f in os.walk(g):
        rel=os.path.relpath(b,g)
        if rel.split("/")[0] in ("objects","logs","hooks","refs","info","rr-cache"): continue
        for n in f:
            if n in ("index","ORIG_HEAD.lock"): continue
            fs.append((os.path.join(rel,n),open(os.path.join(b,n),"rb").read()))
    for n,c in sorted(fs): out.append(("file "+n,c))
    return out
def clock_normalizer(repo, env, start, end):
    """Canonicalize changing commit names while preserving their content and ancestry."""
    listing = subprocess.check_output(
        [GIT, "cat-file", "--batch-all-objects", "--batch-check=%(objecttype) %(objectname)"],
        cwd=repo, env=env)
    commits = [row.split()[1] for row in listing.splitlines() if row.startswith(b"commit ")]
    records = subprocess.check_output([GIT, "cat-file", "--batch"], input=b"\n".join(commits) + b"\n",
                                      cwd=repo, env=env) if commits else b""
    contents = {}
    cursor = 0
    for oid in commits:
        line = records.index(b"\n", cursor)
        size = int(records[cursor:line].split()[2])
        contents[oid] = records[line + 1:line + 1 + size]
        cursor = line + size + 2

    names = {}
    timestamp = re.compile(rb"(?<= )\d{10}(?= [+-]\d{4}$)")
    def identity(oid):
        if oid not in names:
            header, sep, body = contents[oid].partition(b"\n\n")
            lines = []
            for line in header.split(b"\n"):
                if line.startswith(b"parent "):
                    line = b"parent " + identity(line[7:])
                elif line.startswith((b"author ", b"committer ")):
                    line = timestamp.sub(lambda m: b"NOW" if start <= int(m[0]) <= end else m[0], line)
                lines.append(line)
            normalized = b"\n".join(lines) + sep + body
            names[oid] = (hashlib.sha256(normalized).hexdigest().encode()[:len(oid)]
                          if normalized != contents[oid] else oid)
        return names[oid]

    # Require unambiguous prefixes even when only one of the colliding IDs changes.
    prefixes = {}
    for oid in commits:
        canonical = identity(oid)
        for length in range(7, len(oid) + 1):
            key = oid[:length]
            prefixes[key] = canonical[:length] if key not in prefixes else key

    raw_time = re.compile(rb"(?<![0-9A-Za-z])\d{10}(?![0-9A-Za-z])")
    display_time = re.compile(
        rb"[A-Z][a-z]{2} [A-Z][a-z]{2} +\d{1,2} \d\d:\d\d:\d\d \d{4} [+-]\d{4}")
    def display(match):
        date = datetime.strptime(match[0].decode(), "%a %b %d %H:%M:%S %Y %z")
        return b"NOW " + match[0][-5:] if start <= date.timestamp() <= end else match[0]

    ids = re.compile(rb"(?<![0-9a-f])[0-9a-f]{7,64}(?![0-9a-f])")
    def normalize(value):
        if isinstance(value, tuple):
            return tuple(map(normalize, value))
        if not isinstance(value, bytes):
            return value
        value = raw_time.sub(lambda m: b"NOW" if start <= int(m[0]) <= end else m[0], value)
        value = display_time.sub(display, value)
        return ids.sub(lambda m: prefixes.get(m[0], m[0]), value)
    return normalize

def one(seed):
    r=random.Random(seed); top=os.path.join(TOP,str(seed)); os.mkdir(top); e=env(top); src=os.path.join(top,"src"); build(r,src,e); L=cmds(r); res=[]
    start = int(time.time())
    normalizers = []
    for exe,n in ((GIT,"g"),(NG,"n")):
        os.mkdir(os.path.join(top,n)); d=os.path.join(top,n,"r"); shutil.copytree(src,d,symlinks=True); rr=[]
        run(GIT,["update-index","-q","--refresh"],d,e)
        for c in L:
            if c[0].startswith("RESOLVE"):
                for b,ds,fs in os.walk(d):
                    if ".git" in ds: ds.remove(".git")
                    for f in fs:
                        p=os.path.join(b,f); t=open(p,"rb").read()
                        if b"<<<<<<<" in t: open(p,"wb").write(b"".join(l for l in t.splitlines(True) if l[:7] not in (b"<<<<<<<",b"=======",b">>>>>>>",b"|||||||")))
                run(GIT,["add","-A"],d,e)
                if c[0]=="RESOLVE": continue
                c=["rebase","--continue"]
            q=run(exe,c,d,e); s=state(d,e); rr.append((c,q,s))
        res.append(rr)
        normalizers.append(clock_normalizer(d, e, start, int(time.time())))
    for i,(a,b) in enumerate(zip(*res)):
        def fixp(x):
            if isinstance(x, tuple):
                return tuple(map(fixp, x))
            return x.replace(b"/n/r", b"/g/r") if isinstance(x, bytes) else x
        left, right = normalizers
        qa=left(fixp(a[1])); qb=right(fixp(b[1])); what=[]
        for k,nm in enumerate(("exit","stdout","stderr")):
            if qa[k]!=qb[k]: what.append((nm,qa[k],qb[k]))
        sa=dict(a[2]); sb=dict(b[2])
        for k in sorted(set(sa)|set(sb)):
            x,y=left(fixp(sa.get(k))),right(fixp(sb.get(k)))
            if x!=y: what.append((k,x,y))
        if what: return seed,L[:i+1],a[0],what
    shutil.rmtree(top); return None
bad=[]
with ThreadPoolExecutor(W) as p:
    for x in p.map(one,range(SEED,SEED+N)):
        if x: bad.append(x)
cnt=collections.Counter()
for s,L,c,w in bad: cnt[" ".join(c[:2] if len(c)>1 and c[1] in("--continue","--skip","--abort","--quit","--show-current-patch","--edit-todo") else c[:1])+": "+",".join(x[0] for x in w)[:70]]+=1
for s,L,c,w in bad[:SHOW]:
    print("seed",s,"|",("; ".join(" ".join(x) for x in L))[:CHARS])
    for nm,x,y in w[:3]: print("  ",nm,"\n     git ",repr(x)[:CHARS],"\n     ngit",repr(y)[:CHARS])
for k,v in cnt.most_common(14): print("%4d %s"%(v,k))
print("rebasepeer: %d runs, %d differ; seeds %s; kept in %s"%(N,len(bad)," ".join(str(b[0]) for b in bad[:12]),TOP)); sys.exit(bool(bad))
