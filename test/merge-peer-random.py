#!/usr/bin/env python3
"""mergepeer.py NGIT SEED COUNT [WORKERS]: merges, rerere, drivers, strategies, replay, merge-tree; ngit against git."""
import re, os, random, shutil, subprocess, sys, tempfile, collections
from concurrent.futures import ThreadPoolExecutor
NG=os.path.abspath(sys.argv[1]); SEED=int(sys.argv[2]); N=int(sys.argv[3]); W=int(sys.argv[4]) if len(sys.argv)>4 else 4
SHOW=int(os.environ.get("SHOW","0")); CHARS=int(os.environ.get("CHARS","400")); ONLY=os.environ.get("ONLY",""); GIT=shutil.which("git"); TOP=tempfile.mkdtemp(prefix="mergepeer-")
def env(h):
    e={k:v for k,v in os.environ.items() if not k.startswith("GIT_")}
    e.update(HOME=h,LC_ALL="C",TZ="UTC",GIT_CONFIG_NOSYSTEM="1",GIT_CONFIG_GLOBAL="/dev/null",GIT_AUTHOR_NAME="A",GIT_AUTHOR_EMAIL="a@x",GIT_COMMITTER_NAME="C",GIT_COMMITTER_EMAIL="c@x",GIT_AUTHOR_DATE="1700000000 +0000",GIT_COMMITTER_DATE="1700000000 +0000",GIT_EDITOR="true"); return e
def run(exe,a,cwd,e,inp=None):
    try: p=subprocess.run([exe]+a,cwd=cwd,env=e,input=inp or b"",capture_output=True,timeout=90); return p.returncode,p.stdout,p.stderr
    except subprocess.TimeoutExpired: return "timeout",b"",b""
def build(r,d,e,fmt):
    run(GIT,["init","-q","-b","main","--object-format="+fmt,d],os.path.dirname(d),e); L={"a":["l%d"%i for i in range(14)],"dir/b":["m%d"%i for i in range(10)],"dir/c":["n%d"%i for i in range(10)],"café":["o%d"%i for i in range(6)]}; tick=[1600000000]
    def save(files):
        for b,ds,fs in os.walk(d):
            if ".git" in ds: ds.remove(".git")
            for f in fs: os.unlink(os.path.join(b,f))
        for n,l in files.items():
            p=os.path.join(d,n); os.makedirs(os.path.dirname(p),exist_ok=True); open(p,"w",newline="").write("\n".join(l)+"\n")
    def commit(files,m):
        tick[0]+=100; save(files); run(GIT,["add","-A"],d,e); ee=dict(e,GIT_AUTHOR_DATE="%d +0000"%tick[0],GIT_COMMITTER_DATE="%d +0000"%tick[0]); run(GIT,["commit","-q","--allow-empty","-m",m],d,ee)
    def mut(files,tag):
        f={k:list(v) for k,v in files.items()}
        for _ in range(r.randrange(1,4)):
            n=r.choice(sorted(f)); x=r.random(); l=f[n]
            if x<.5: l[r.randrange(len(l))]="%s%d"%(tag,r.randrange(3))
            elif x<.6: l.insert(r.randrange(len(l)),"ins"+tag)
            elif x<.68: f[n]=[z+r.choice([" ","\r","\t"]) for z in l]
            elif x<.76 and len(f)>2: del f[n]
            elif x<.86: f[r.choice(["ren","new/x","dir2/"+os.path.basename(n)])]=f.pop(n)
            elif x<.92: f={(k.replace("dir/","moved/")):v for k,v in f.items()}
            else: f["add"+r.choice("xy")]=["add",tag,str(r.randrange(2))]
        return f
    if r.random()<.35:
        at=[r.choice(["a","*","dir/*"])+" "+r.choice(["merge=union","merge=binary","-merge","merge=drv","merge=drv","merge=nodrv","merge","merge=text","conflict-marker-size=10","text eol=crlf","merge=fail"]) for _ in range(r.randrange(1,3))]; L[".gitattributes"]=at
    commit(L,"base"); run(GIT,["tag","base"],d,e); br={}
    for b in("s1","s2","s3"):
        run(GIT,["switch","-q","-c",b,"base"],d,e); f=L
        for i in range(r.randrange(1,3)): f=mut(f,b); commit(f,"%s-%d"%(b,i))
        br[b]=f
    run(GIT,["switch","-q","main"],d,e); f=L
    for i in range(r.randrange(0,3)): f=mut(f,"M"); commit(f,"M-%d"%i)
    if r.random()<.2: run(GIT,["switch","-q","-c","cc","s1"],d,e); run(GIT,["merge","-q","-X","ours","--no-edit","s2"],d,e); run(GIT,["reset","-q","--hard"],d,e); run(GIT,["switch","-q","main"],d,e); run(GIT,["merge","-q","-X","theirs","--no-edit","s1"],d,e); run(GIT,["reset","-q","--hard"],d,e)
    if r.random()<.1: run(GIT,["switch","-q","--orphan","orph"],d,e); commit({"o":["o"]},"orph"); run(GIT,["switch","-q","main"],d,e)
    if r.random()<.15: run(GIT,["tag","-a","-m","tag text","v1","s1"],d,e)
def cmds(r):
    B=lambda:r.choice(["s1","s1","s2","s2","s3","v1","cc","orph","base","s1~1","nosuch","HEAD"]); ch=r.choice
    def X():
        o=[]
        for _ in range(r.choice([0,0,1,1,2])): o += ["-X",ch(["ours","theirs","renormalize","no-renormalize","subtree","subtree=dir","find-renames","find-renames=90","find-renames=30%","rename-threshold=60%","no-renames","patience","histogram","diff-algorithm=minimal","diff-algorithm=bad","ignore-space-change","ignore-all-space","ignore-space-at-eol","ignore-cr-at-eol","bogus"])]
        return o
    def St(): return ch([[]]*5+[["-s",ch(["ort","recursive","resolve","octopus","ours","subtree","bogus","ort"])],["-s","resolve","-s","ort"],["-s","octopus","-s","ours"]])
    def merge():
        o=["merge"]+St()+X()
        for x,p in(("--no-ff",.1),("--ff-only",.05),("--squash",.08),("--no-commit",.1),("--stat",.07),("-n",.05),("--log",.06),("--log=1",.04),("-q",.06),("-v",.05),("--rerere-autoupdate",.08),("--no-rerere-autoupdate",.03),("--allow-unrelated-histories",.1),("--autostash",.05),("--signoff",.05),("--no-edit",.2),("--into-name=zz",.04),("--cleanup=scissors",.05),("--compact-summary",.03)):
            if r.random()<p: o.append(x)
        if r.random()<.1: o += ["-m","msg"]
        return o+[B() for _ in range(ch([1,1,1,1,2,2,3]))]
    g={"merge":merge,"rerere":lambda:["rerere"]+ch([[],["status"],["diff"],["remaining"],["clear"],["gc"],["forget","a"],["forget","."],["forget"],["bogus"]]),
    "pick":lambda:[ch(["cherry-pick","revert"]),"--no-edit"][:2]+St()[:2]+X()+ch([[],["--rerere-autoupdate"],["-n"]])+[B()],"seq":lambda:[ch(["merge","cherry-pick","revert","rebase"]),ch(["--continue","--abort","--quit"])],
    "rebase":lambda:["rebase"]+X()+ch([[],["--rerere-autoupdate"],["--onto","s3"]])+[B()],"replay":lambda:["replay"]+ch([["--onto","main","base..s1"],["--onto","s3","base..s1","base..s2"],["--advance","main","base..s1"],["--advance","main","s1~1..s1","^s2"],["--contained","--onto","main","base..s1"],["--onto","main","s1"],["--onto","main","main..s1"],["base..s1"],["--advance","nosuch","base..s1"],["--onto","main","--advance","main","base..s1"],["--onto","main","base..s1","--"]]),
    "mt":lambda:["merge-tree"]+ch([["--write-tree"],[],["--write-tree","--name-only"],["--write-tree","-z"],["--write-tree","--no-messages"],["--messages"],["--merge-base=base"],["--write-tree","--merge-base","s3"],["--allow-unrelated-histories"],["--trivial-merge","base"],["base"]])+X()+[B(),B()],"mts":lambda:["merge-tree","--stdin"]+ch([[],["--name-only"],["-z"],["--no-messages"]]),
    "mf":lambda:["merge-file","-p"]+ch([[],["--ours"],["--union"],["--diff3"],["--zdiff3"],["-q"],["--marker-size=9"],["--object-id"],["-L","x","-L","y"],["--diff-algorithm=patience"]])+( ["HEAD:a","base:a","s1:a"] if r.random()<.5 else ["a","dir/b","dir/c"]),
    "mi":lambda:["merge-index"]+ch([["-o"],["-q"],[],["-o","-q"]])+[ch(["echo","git-merge-one-file","false"])]+ch([["-a"],["--","a"],["a"]]),"helper":lambda:[ch(["merge-recursive","merge-ours","merge-resolve","merge-octopus","merge-subtree","merge-recursive-ours","merge-recursive-theirs"])]+ch([["base","--","HEAD","s1"],["base","--","HEAD","s1","s2"],["--","HEAD","s1"],["base","--","HEAD"],[]]),
    "fmm":lambda:["fmt-merge-msg"]+ch([[],["--log"],["--log=1"],["-m","hi"],["--into-name=q"],["--no-log"]])+["-F",".git/FH"],"res":lambda:["RESOLVE"],"rst":lambda:["reset","-q","--hard",ch(["HEAD","main","HEAD~1"])],"dirty":lambda:["DIRTY",ch(["a","dir/b","addx","new/x"])],"stash":lambda:ch([["stash","push","-q"],["stash","apply"],["stash","pop"]]),"am":lambda:["AM",ch(["s1","s2"])],
    "look":lambda:ch([["diff"],["status"],["ls-files","-u"],["log","-1","--format=%B%P"],["diff","--cached","--stat"],["log","--remerge-diff","-1"]])}
    w=["merge"]*9+["rerere"]*4+["pick"]*2+["seq"]*3+["rebase"]*2+["replay"]*2+["mt"]*3+["mts","mf","mi","helper","helper","fmm","res","res","res","rst","rst","dirty","stash","am","look"]
    if ONLY: w=[x for x in w if x in ONLY.split(",")+["res","rst"]]
    return [g[ch(w)]() for _ in range(r.randrange(3,10))]
def state(d,e):
    o=[]
    for a in(["for-each-ref"],["symbolic-ref","-q","HEAD"],["ls-files","-s"],["status","--porcelain","-uall"],["log","--all","--format=%H %T %P %B"],["reflog","--format=%H %gs"]): o.append((" ".join(a)[:22],run(GIT,a,d,e)[:2]))
    for b,ds,fs in os.walk(d):
        rel=os.path.relpath(b,d)
        if rel==".git": ds[:]=[x for x in ds if x in("rr-cache","sequencer","rebase-merge","rebase-apply")]
        ds.sort()
        for f in sorted(fs):
            if rel==".git" and f in("index","config","FH","COMMIT_EDITMSG","ORIG_HEAD.lock") or f=="patch-merge-index": continue
            o.append(("F "+os.path.join(rel,f),open(os.path.join(b,f),"rb").read()))
    return o
def one(seed):
    r=random.Random(seed); top=os.path.join(TOP,str(seed)); os.mkdir(top); e=env(top); src=os.path.join(top,"src"); fmt=r.choice(["sha1"]*5+["sha256"]); build(r,src,e,fmt)
    conf=[]
    for k,v,p in(("rerere.enabled","true",.55),("rerere.autoupdate","true",.12),("merge.conflictStyle",r.choice(["diff3","zdiff3","merge"]),.2),("merge.renames",r.choice(["false","copies","true"]),.06),("merge.directoryRenames",r.choice(["true","false","conflict"]),.15),("merge.renameLimit","1",.04),("merge.stat","false",.06),("merge.log","true",.06),("merge.ff",r.choice(["false","only"]),.06),("merge.verbosity",r.choice(["0","1","5"]),.07),("merge.renormalize","true",.05),("branch.main.mergeOptions",r.choice(["--no-ff","--squash","-s ours"]),.05),("merge.suppressDest",r.choice(["main",""]),.04),("merge.default",r.choice(["union","drv"]),.05),("diff.algorithm","histogram",.05),("merge.branchdesc","true",.03),("branch.s1.description","desc here",.06),("merge.nodrv.name","only a name",.1),("rerere.log","x",0),("merge.autoStash","true",.04)):
        if r.random()<p: conf.append((k,v))
    conf += [("merge.drv.name","my driver"),("merge.drv.driver",r.choice(["echo \"%L %P\" >>.git/drvlog; cat %B >>%A","cp %B %A","git merge-file --ours %A %O %B","echo %S %X %Y; exit 1","sh -c 'exit 0' %O %A %B","nosuchprogram %A"])),("merge.fail.driver","exit "+r.choice(["1","2","129","200"]))]
    if r.random()<.2: conf.append(("merge.drv.recursive",r.choice(["binary","text"])))
    for k,v in conf: run(GIT,["config",k,v],src,e)
    open(src+"/.git/FH","wb").write(b"".join(run(GIT,["rev-parse",b],src,e)[1].strip()+b"\t"+(b"" if r.random()<.05 else b"\t")+b"branch '"+b.encode()+b"' of ../x\n" for i,b in enumerate(("s1","s2")))); L=cmds(r); sub=r.random()<.08; res=[]
    for exe,n in((GIT,"g"),(NG,"n")):
        os.mkdir(os.path.join(top,n)); d=os.path.join(top,n,"r"); shutil.copytree(src,d,symlinks=True); run(GIT,["update-index","-q","--refresh"],d,e); out=[]; bn=os.path.join(top,n,"bin"); os.mkdir(bn); open(bn+"/git-merge-one-file","w").write('#!/bin/sh\nexec "%s" merge-one-file "$@"\n'%exe); os.chmod(bn+"/git-merge-one-file",0o755); ee=dict(e,PATH=bn+":"+e["PATH"])
        for c in L:
            if c[0]=="RESOLVE":
                for b,ds,fs in os.walk(d):
                    if ".git" in ds: ds.remove(".git")
                    for f in fs:
                        p=os.path.join(b,f); t=open(p,"rb").read()
                        if b"<<<<<<<" in t: open(p,"wb").write(b"".join(l for l in t.splitlines(True) if l[:7] not in(b"<<<<<<<",b"=======",b">>>>>>>",b"|||||||")))
                run(GIT,["add","-A"],d,e); c=["commit","-q","-m","res"]
            if c[0]=="DIRTY":
                p=os.path.join(d,c[1]); os.makedirs(os.path.dirname(p),exist_ok=True)
                if not os.path.isdir(p): open(p,"a").write("dirty\n")
                continue
            inp=None
            if c[0]=="AM": inp=run(GIT,["format-patch","--stdout","base.."+c[1]],d,e)[1]; c=["am","-3"]
            if c[0]=="merge-tree" and "--stdin" in c: inp=b"s1 s2\nmain s3\nbase -- s1 s2\n"
            cw=os.path.join(d,"dir") if sub and os.path.isdir(os.path.join(d,"dir")) else d
            q=run(exe,c,cw,ee,inp); fx=lambda x:re.sub(rb"\.merge_file_\w{6}",b".merge_file_X",x.replace(("/%s/"%n).encode(),b"/g/")); out.append((c,q[0],fx(q[1]),fx(q[2]),state(d,e)))
        res.append(out)
    for i,(x,y) in enumerate(zip(*res)):
        w=[(nm,x[j],y[j]) for j,nm in((1,"exit"),(2,"stdout"),(3,"stderr")) if x[j]!=y[j]]; a,b=dict(x[4]),dict(y[4]); w += [(k,a.get(k),b.get(k)) for k in sorted(set(a)|set(b)) if a.get(k)!=b.get(k)]
        if w: return seed,"fmt=%s conf=%s attr=%s"%(fmt,["%s=%s"%z for z in conf],open(src+"/.gitattributes").read().split("\n") if os.path.exists(src+"/.gitattributes") else ""),L[:i],x[0],w
    shutil.rmtree(top); return None
with ThreadPoolExecutor(W) as p: bad=[x for x in p.map(one,range(SEED,SEED+N)) if x]
cnt=collections.Counter("%s: %s"%(b[3][0],",".join(z[0] for z in b[4])[:60]) for b in bad)
for s,i,pre,c,w in bad[:SHOW]:
    print("seed",s,i[:420],"| before:","; ".join(" ".join(z) for z in pre)[-200:],"|"," ".join(c))
    for nm,x,y in w[:3]: print("  ",nm,"\n     git ",repr(x)[:CHARS],"\n     ngit",repr(y)[:CHARS])
for k,v in cnt.most_common(16): print("%4d %s"%(v,k))
print("mergepeer: %d seeds, %d differ; %s; kept in %s"%(N,len(bad)," ".join(str(b[0]) for b in bad[:12]),TOP)); sys.exit(bool(bad))
