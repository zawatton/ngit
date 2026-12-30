#!/usr/bin/env python3
"""wirepeer.py NGIT SEED COUNT [WORKERS]: push and fetch options over file, git:// (daemon) and ext::, ngit against git."""
import re,os,random,shutil,subprocess,sys,tempfile,collections,socket,time
from concurrent.futures import ThreadPoolExecutor
NG=os.path.abspath(sys.argv[1]); SEED=int(sys.argv[2]); N=int(sys.argv[3]); W=int(sys.argv[4]) if len(sys.argv)>4 else 4
SHOW=int(os.environ.get("SHOW","0")); CHARS=int(os.environ.get("CHARS","400")); GIT=shutil.which("git"); TOP=tempfile.mkdtemp(prefix="wirepeer-")
def env(h):
    e={k:v for k,v in os.environ.items() if not k.startswith("GIT_")}
    e.update(HOME=h,LC_ALL="C",TZ="UTC",GIT_CONFIG_NOSYSTEM="1",GIT_CONFIG_GLOBAL="/dev/null",GIT_AUTHOR_NAME="A",GIT_AUTHOR_EMAIL="a@x",GIT_COMMITTER_NAME="C",GIT_COMMITTER_EMAIL="c@x",GIT_AUTHOR_DATE="1700000000 +0000",GIT_COMMITTER_DATE="1700000000 +0000",GIT_EDITOR="true",GIT_TERMINAL_PROMPT="0"); return e
def run(exe,a,cwd,e,inp=None):
    try: p=subprocess.run([exe]+a,cwd=cwd,env=e,input=inp or b"",capture_output=True,timeout=60); return p.returncode,p.stdout,p.stderr
    except subprocess.TimeoutExpired: return "timeout",b"",b""
def one(seed):
    r=random.Random(seed); top=os.path.join(TOP,str(seed)); os.mkdir(top); e=env(top); src=os.path.join(top,"src"); os.mkdir(src); fmt=r.choice(["sha1"]*5+["sha256"]); tick=[1600000000]
    def g(d,*a): ee=dict(e,GIT_COMMITTER_DATE="%d +0000"%tick[0],GIT_AUTHOR_DATE="%d +0000"%tick[0]); return run(GIT,list(a),d,ee)
    def co(d,m):
        tick[0]+=86400; open(d+"/"+r.choice("abc"),"a").write(m+"\n"); g(d,"add","-A"); g(d,"commit","-q","-m",m)
        if r.random()<.25: g(d,"tag",*r.choice([[],["-a","-m","x"]]),"t-"+m)
    w=src+"/w"; g(src,"init","-q","-b","main","--object-format="+fmt,w)
    for i in range(r.randrange(2,8)): co(w,"c%d"%i)
    for b in r.sample(["b1","b2","x/y","é"],r.randrange(0,4)): g(w,"branch",b,"HEAD~%d"%r.randrange(0,2))
    g(src,"clone","-q","--bare",w,"srv.git"); g(src,"clone","-q","--bare",w,"two.git")
    if r.random()<.2: g(src+"/srv.git","branch","-m","b1","gone")
    dep=r.choice([[]]*4+[["--depth=1"],["--depth=2"],["--depth=2","--no-single-branch"]]); g(src,"clone","-q",*dep,"file://"+src+"/srv.git","cl"); c=src+"/cl"
    if not os.path.isdir(c+"/.git"): return None
    for i in range(r.randrange(0,3)): co(w,"s%d"%i)
    if r.random()<.25: tick[0]+=1; g(w,"commit","-q","--amend","-m","rewritten")
    g(w,"push","-q","-f",src+"/srv.git","main")
    if r.random()<.3: g(w,"tag","-f","moved","HEAD~1"); g(w,"push","-q","-f",src+"/srv.git","moved")
    for b in ("b1","b2"):
        if r.random()<.4: g(c,"switch","-q",b)
    for i in range(r.randrange(0,3)): co(c,"l%d"%i)
    g(c,"branch","loc")
    if r.random()<.5: g(c,"switch","-q","main")
    if r.random()<.3: co(c,"lm")
    srvc=[(k,v) for k,v,p in (("receive.advertisePushOptions","true",.5),("receive.denyDeletes","true",.08),("receive.denyNonFastForwards","true",.1),("receive.fsckObjects","true",.1),("uploadpack.hideRefs","refs/heads/b1",.08),("transfer.hideRefs","refs/tags",.06),("uploadpack.allowAnySHA1InWant","true",.3),("uploadpack.allowFilter","true",.5),("receive.shallowUpdate","true",.2),("daemon.receivepack","true",.85),("receive.maxInputSize","200",.05),("uploadpack.advertiseBundleURIs","true",.05),("receive.advertiseAtomic","false",.08),("transfer.advertiseSID","true",.05)) if r.random()<p]
    clc=[(k,v) for k,v,p in (("push.default",r.choice(["nothing","matching","current","upstream","simple"]),.3),("push.followTags","true",.08),("push.useForceIfIncludes","true",.08),("push.pushOption","cfg",.05),("push.autoSetupRemote","true",.08),("fetch.prune","true",.1),("fetch.pruneTags","true",.05),("fetch.output",r.choice(["compact","full"]),.05),("fetch.parallel","2",.05),("fetch.all","true",.04),("remote.origin.prune","true",.05),("remote.origin.tagOpt",r.choice(["--no-tags","--tags"]),.06),("remote.origin.mirror","true",.03),("remote.pushDefault","two",.05),("branch.main.pushRemote","two",.04),("protocol.version",r.choice("012"),.3),("push.negotiate","true",.04),("remote.origin.push",r.choice(["refs/heads/*:refs/heads/q/*","+refs/heads/main:refs/heads/main"]),.05),("fetch.writeCommitGraph","false",.03),("remotes.grp","origin two",.3)) if r.random()<p]
    tr=r.choice(["file","file","path","git","git","ext"]); ch=r.choice; ref=lambda:ch(["main","b1","b2","loc","t-c0","HEAD","nosuch","x/y"])
    def lease(): return ch([["--force-with-lease"],["--force-with-lease=main"],["--force-with-lease=main:HEAD~1"],["--force-with-lease=main:"],["--force-with-lease=main:origin/main"],["--force-with-lease","--force-if-includes"],["--no-force-with-lease"],["-f"],["-f"]])
    def push():
        o=["push"]
        for x,p in ((["--atomic"],.12),(["-n"],.08),(["--porcelain"],.12),(["--follow-tags"],.1),(["--no-follow-tags"],.03),(["-o","opt=1"],.12),(["--prune"],.06),(["-u"],.08),(["-q"],.07),(["-v"],.08),(["--no-verify"],.02),(["--thin"],.03),(["--no-thin"],.03),(["--no-progress"],.02),(["--receive-pack=git-receive-pack"],.03),(["--recurse-submodules=check"],.03),(["--repo=two"],.02),(["-4"],.02)):
            if r.random()<p: o+=x
        if r.random()<.35: o+=lease()
        k=r.random()
        if k<.15: return o
        if k<.3: return o+ch([["--all"],["--mirror"],["--tags"],["--branches"],["--delete","origin","b1"],["--delete","origin","nosuch"],["origin",":"],["origin","+:"]])
        return o+["origin"]+[ch(["","","+"])+ch([ref(),"%s:%s"%(ref(),ch(["main","new","refs/tags/nt","refs/heads/b1","refs/x/y"])),":b1",":b2","refs/heads/*:refs/heads/z/*","tag","HEAD~1:main","^b1"]) for _ in range(ch([1,1,2,3]))]
    def fetch():
        o=["fetch"]
        for x,p in ((["--prune"],.12),(["--prune-tags"],.05),(["--tags"],.08),(["--no-tags"],.06),(["-f"],.08),(["--dry-run"],.07),(["--atomic"],.08),(["--porcelain"],.1),(["-v"],.1),(["-q"],.05),(["--append"],.04),(["--depth=%d"%r.randrange(1,4)],.08),(["--deepen=1"],.05),(["--unshallow"],.05),(["--shallow-since=2020-09-15"],.05),(["--shallow-exclude=main"],.03),(["--shallow-exclude=t-c0"],.04),(["--update-shallow"],.04),(["--refmap="],.04),(["--refmap=refs/heads/*:refs/remotes/rm/*"],.04),(["--set-upstream"],.05),(["--prefetch"],.04),(["--negotiation-tip=HEAD"],.05),(["--negotiation-tip=nosuch"],.02),(["--server-option=a"],.04),(["--jobs=3"],.05),(["--no-write-fetch-head"],.05),(["--filter=blob:none"],.04),(["--no-auto-gc"],.03),(["-k"],.03),(["-u"],.03),(["--show-forced-updates"],.03),(["--no-show-forced-updates"],.04),(["--refetch"],.03),(["--negotiate-only"],.02)):
            if r.random()<p: o+=x
        k=r.random()
        if k<.25: return o
        if k<.35: return o+ch([["--all"],["--multiple","origin","two"],["grp"],["--multiple","grp"],["nosuch"],["two"]])
        return o+["origin"]+[ch(["","","+"])+ch(["main","b1","main:new","nosuch","refs/heads/*:refs/up/*","tag t-c0","refs/tags/*:refs/tags/*","HEAD","main:main","moved","^refs/heads/b1"]) for _ in range(ch([0,1,1,2]))]
    def more(): return ch([["ls-remote"]+ch([[],["--symref"],["--heads"],["--sort=-refname"],["origin","ma*"],["-q"]]),["pull"]+ch([[],["--rebase"],["--ff-only"],["--no-rebase","--no-edit"]]),["send-pack"]+ch([[],["--all"],["--dry-run"],["--force"],["--mirror"],["--atomic"]])+["PATH"]+ch([["main"],["loc:refs/heads/sp"],[]]),["fetch-pack"]+ch([[],["--all"],["-k"],["-q"],["-v"],["--depth=1"]])+["PATH"]+ch([["refs/heads/main"],["nosuch"],[]]),["remote","show","origin"],["remote","update"]+ch([[],["-p"],["grp"]]),["clone","-q"]+ch([["--bare"],["--mirror"],["--depth=1"],["--single-branch"],["--filter=blob:none"]])+["URL","k%d"%r.randrange(9)],["status","-sb"],["bundle","create","b.bdl","--all"],["remote","prune","origin"],["push","--signed=no","origin","HEAD:refs/heads/ns"]])
    L=[ch([push,push,push,fetch,fetch,fetch,more])() for _ in range(r.randrange(2,7))]
    L=[[y for x in c for y in(x.split(" ") if x.startswith("tag ") else [x])] for c in L]
    dopt=[x for x,p in (("--strict-paths",.1),("--verbose",.1),("--reuseaddr",.5)) if r.random()<p]; exall=r.random()<.8; res=[]
    dm=r.random()<.5
    for exe,n in ((GIT,"g"),(NG,"n")):
        b=os.path.join(top,n); shutil.copytree(src,b,symlinks=True); c=b+"/cl"; s=b+"/srv.git"; proc=None; port=0
        for k,v in srvc: run(GIT,["config",k,v],s,e)
        h=s+"/hooks/pre-receive"; os.makedirs(os.path.dirname(h),exist_ok=True); open(h,"w").write('#!/bin/sh\nsort\necho "opts ${GIT_PUSH_OPTION_COUNT-none} $GIT_PUSH_OPTION_0 $GIT_PUSH_OPTION_1"\n'); os.chmod(h,0o755)
        url={"file":"file://"+s,"path":s,"ext":"ext::git %%s %s"%s}.get(tr)
        try:
            if tr=="git":
                for _ in range(5):
                    k=socket.socket(); k.bind(("127.0.0.1",0)); port=k.getsockname()[1]; k.close()
                    proc=subprocess.Popen([exe if dm else GIT,"daemon","--listen=127.0.0.1","--port=%d"%port,"--base-path="+b]+dopt+(["--export-all"] if exall else []),env=e,stdin=subprocess.DEVNULL,stdout=subprocess.DEVNULL,stderr=subprocess.DEVNULL,start_new_session=True); ok=False
                    for _ in range(100):
                        try: socket.create_connection(("127.0.0.1",port),1).close(); ok=True; break
                        except OSError: time.sleep(.05)
                        if proc.poll() is not None: break
                    if ok: break
                url="git://127.0.0.1:%d/srv.git"%port
            run(GIT,["remote","set-url","origin",url],c,e); run(GIT,["remote","add","two",b+"/two.git"],c,e); out=[]
            if tr=="ext": run(GIT,["config","protocol.ext.allow","always"],c,e)
            for k,v in clc: run(GIT,["config",k,v],c,e)
            def fx(x):
                x=x.replace(b.encode(),b"BASE").replace(b":%d/"%port,b":PORT/").replace(b"port %d)"%port,b"port PORT)") if isinstance(x,bytes) else x; return re.sub(rb"[0-9.]+ [KM]iB(/s)?|[0-9]+ bytes \| [^|]*\| ",b"SIZE",x) if isinstance(x,bytes) else x
            for a in L:
                q=run(exe,[{"PATH":s,"URL":url}.get(x,x) for x in a],c,e); st=[]
                for d in(c,s,b+"/two.git"):
                    for z in(["for-each-ref","--format=%(refname) %(objectname) %(symref)"],["config","--local","--list"],["fsck","--connectivity-only"]): st.append((os.path.basename(d)+" "+z[0],tuple(map(fx,run(GIT,z,d,e)))))
                for f in("cl/.git/FETCH_HEAD","cl/.git/shallow","srv.git/shallow"): p=b+"/"+f; st.append((f,fx(open(p,"rb").read()) if os.path.exists(p) else None))
                st.append(("reflog",tuple(map(fx,run(GIT,["log","-g","--all","--format=%gd %H %gs"],c,e))))); st.append(("HEAD",run(GIT,["status","--porcelain=v2","-b"],c,e)[1])); out.append((a,q[0],fx(q[1]),fx(q[2]),st))
        finally:
            if proc:
                import signal
                try: os.killpg(proc.pid,signal.SIGTERM)
                except ProcessLookupError: pass
                proc.wait()
        res.append(out)
    for i,(x,y) in enumerate(zip(*res)):
        w=[(nm,x[j],y[j]) for j,nm in((1,"exit"),(2,"stdout"),(3,"stderr")) if x[j]!=y[j]]; w+=[(k[0],k[1],m[1]) for k,m in zip(x[4],y[4]) if k[1]!=m[1]]
        if w: return seed,"tr=%s ownd=%s fmt=%s dep=%s srv=%s cl=%s"%(tr,dm,fmt,dep,["%s=%s"%z for z in srvc],["%s=%s"%z for z in clc]),L[:i],x[0],w
    shutil.rmtree(top); return None
with ThreadPoolExecutor(W) as p: bad=[x for x in p.map(one,range(SEED,SEED+N)) if x]
cnt=collections.Counter("%s: %s"%(b[3][0],",".join(z[0] for z in b[4])[:60]) for b in bad)
for s,i,pre,c,w in bad[:SHOW]:
    print("seed",s,i[:420],"| before:","; ".join(" ".join(z) for z in pre)[-160:],"|"," ".join(c))
    for nm,x,y in w[:3]: print("  ",nm,"\n     git ",repr(x)[:CHARS],"\n     ngit",repr(y)[:CHARS])
for k,v in cnt.most_common(16): print("%4d %s"%(v,k))
print("wirepeer: %d seeds, %d differ; %s; kept in %s"%(N,len(bad)," ".join(str(b[0]) for b in bad[:12]),TOP)); sys.exit(bool(bad))
