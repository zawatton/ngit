#!/usr/bin/env python3
"""httppeer.py NGIT SEED COUNT [WORKERS]: HTTP client and http-backend of ngit against git."""
import os,random,shutil,subprocess,sys,tempfile,threading,base64,collections,http.server,re
from concurrent.futures import ThreadPoolExecutor
NG=os.path.abspath(sys.argv[1]); SEED=int(sys.argv[2]); N=int(sys.argv[3]); W=int(sys.argv[4]) if len(sys.argv)>4 else 4
SHOW=int(os.environ.get("SHOW","0")); CHARS=int(os.environ.get("CHARS","400")); GIT=shutil.which("git"); TOP=tempfile.mkdtemp(prefix="httppeer-")
def env(h):
    e={k:v for k,v in os.environ.items() if not k.startswith("GIT_") and "proxy" not in k.lower() and k not in("SSH_ASKPASS","DISPLAY")}
    e.update(HOME=h,LC_ALL="C",TZ="UTC",GIT_CONFIG_NOSYSTEM="1",GIT_CONFIG_GLOBAL="/dev/null",GIT_AUTHOR_NAME="A",GIT_AUTHOR_EMAIL="a@x",GIT_COMMITTER_NAME="C",GIT_COMMITTER_EMAIL="c@x",GIT_AUTHOR_DATE="1700000000 +0000",GIT_COMMITTER_DATE="1700000000 +0000",GIT_TERMINAL_PROMPT="0"); return e
def run(exe,a,cwd,e,inp=None):
    try: p=subprocess.run([exe]+a,cwd=cwd,env=e,input=inp,stdin=None if inp is not None else subprocess.DEVNULL,capture_output=True,timeout=100); return p.returncode,p.stdout,p.stderr
    except subprocess.TimeoutExpired: return "timeout",b"",b""
class H(http.server.BaseHTTPRequestHandler):
    protocol_version="HTTP/1.1"
    def log_message(self,*a): pass
    def do_GET(self): self.go()
    def do_POST(self): self.go()
    def do_HEAD(self): self.go()
    def out(self,code,hd,body):
        self.send_response(code)
        for k,v in hd: self.send_header(k,v)
        self.send_header("Content-Length",str(len(body))); self.end_headers()
        if self.command!="HEAD": self.wfile.write(body)
    def go(self):
        s=self.server; te=self.headers.get("Transfer-Encoding","")
        if "chunked" in te:
            b=b""
            while True:
                n=int(self.rfile.readline().strip() or b"0",16); b+=self.rfile.read(n); self.rfile.readline()
                if n==0: break
        else: b=self.rfile.read(int(self.headers.get("Content-Length") or 0))
        auth=self.headers.get("Authorization"); s.log.append((self.command,self.path,auth,self.headers.get("X-Extra"),self.headers.get("Git-Protocol"),self.headers.get("Content-Type")))
        path,_,q=self.path.partition("?")
        if path.startswith("/r/"): return self.out(s.rcode,[("Location","http://%s:%d%s"%(s.rhost,s.server_port,self.path[2:]))],b"")
        if s.user and auth!="Basic "+base64.b64encode(s.user).decode(): return self.out(401,[("WWW-Authenticate",'Basic realm="x"')],b"no\n")
        if s.err and s.err[0] in self.path: return self.out(s.err[1],[("Content-Type","text/plain")],b"remote text\n")
        if s.dumb:
            f=os.path.normpath(s.root+path)
            if os.path.isfile(f): return self.out(200,[("Content-Type","text/plain")],open(f,"rb").read())
            return self.out(404,[],b"")
        e=dict(s.env); e.update(GIT_PROJECT_ROOT=s.root,PATH_INFO=path,QUERY_STRING=q,REQUEST_METHOD=self.command,CONTENT_TYPE=self.headers.get("Content-Type",""),GIT_HTTP_EXPORT_ALL="1",REMOTE_ADDR="127.0.0.1")
        if s.user: e["REMOTE_USER"]=s.user.split(b":")[0].decode()
        if self.headers.get("Content-Encoding"): e["HTTP_CONTENT_ENCODING"]=self.headers["Content-Encoding"]
        if self.headers.get("Git-Protocol"): e["HTTP_GIT_PROTOCOL"]=self.headers["Git-Protocol"]
        if "chunked" not in te: e["CONTENT_LENGTH"]=str(len(b))
        rc,o,er=run(s.backend,["http-backend"],s.root,e,b); s.berr.append((rc,er)); h,_,body=o.partition(b"\r\n\r\n"); hd=[tuple(x.decode().split(": ",1)) for x in h.split(b"\r\n") if b": " in x]
        code=200
        for k,v in hd:
            if k=="Status": code=int(v.split()[0])
        self.out(code,[(k,v) for k,v in hd if k not in("Status","Content-Length")],body)
def one(seed):
    r=random.Random(seed); top=os.path.join(TOP,str(seed)); os.mkdir(top); e=env(top); fmt=r.choice(["sha1"]*4+["sha256"])
    w=os.path.join(top,"w"); run(GIT,["init","-q","-b","main","--object-format="+fmt,w],top,e)
    def commits(d,n,t):
        for i in range(n):
            open(os.path.join(d,r.choice("abc")),"a").write("%s %d %d\n"%(t,i,r.randrange(999))); 
            if r.random()<.1: open(os.path.join(d,"big"),"wb").write(random.Random(seed).randbytes(300000))
            run(GIT,["add","-A"],d,e); run(GIT,["commit","-q","-m","%s%d"%(t,i)],d,e)
            if r.random()<.2: run(GIT,["tag",*r.choice([[],["-a","-m","x"]]),"%s-%d"%(t,i)],d,e)
            if r.random()<.2: run(GIT,["branch","b%s%d"%(t,i)],d,e)
    commits(w,r.randrange(1,9),"c"); dumb=r.random()<.35; user=r.choice([None,None,b"us er:p@ss:w",b"bob:secret"]); empty=r.random()<.05
    kind=r.choice(["packed","loose","mixed"]); base=os.path.join(top,"base"); os.mkdir(base); bare=os.path.join(base,"x.git")
    if empty: run(GIT,["init","-q","--bare","--object-format="+fmt,bare],top,e)
    else: run(GIT,["clone","-q","--bare",w,bare],top,e)
    if kind!="loose": run(GIT,["repack","-adq"],bare,e)
    if kind=="mixed" and not empty: commits(w,2,"m"); run(GIT,["push","-q",bare,"main"],w,e)
    run(GIT,["update-server-info"],bare,e)
    if r.random()<.6: run(GIT,["config","http.receivepack","true"],bare,e)
    if r.random()<.1: run(GIT,["config","http.uploadpack","false"],bare,e)
    if r.random()<.1: run(GIT,["config","uploadpack.hideRefs","refs/tags"],bare,e)
    redir=r.random()<.15; rcode=r.choice([301,302,307,308]); rhost=r.choice(["127.0.0.1","localhost"]); err=r.choice([None]*8+[("info/refs",403),("info/refs",500),("info/refs",404),("git-upload-pack",500),("/HEAD",404)])
    how=r.choice(["url","url-user","askpass","helper","store","none","wrong"]) if user else r.choice(["none","askpass"])
    o=[]
    if r.random()<.2: o+=["-c","protocol.version=%d"%r.choice([0,1,2])]
    if r.random()<.15: o+=["-c","http.extraHeader=X-Extra: q w"]
    if r.random()<.15: o+=["-c","http.followRedirects=%s"%r.choice(["true","false","initial"])]
    if r.random()<.1: o+=["-c","credential.useHttpPath=true"]
    if r.random()<.1 and user: o+=["-c","http.proactiveAuth=basic"]
    if r.random()<.1: o+=["-c","http.postBuffer=%d"%r.choice([1000,70000])]
    if r.random()<.08: o+=["-c","http.userAgent=me"]
    seqr=r.getstate(); res=[]
    ntry=r.choice(["ls","clone"]); ex=r.choice([[],[],["--bare"],["--mirror"],["--depth=1"],["-b","nosuch"],["--no-tags"],["-n"],["--single-branch"],["-q"],["-v"]]); path=r.choice(["/x.git"]*8+["/x.git/","/nosuch.git","/x"])
    lsx=r.choice([[],["--heads"],["--symref"],["--tags"],["-q"],["--exit-code"]]); pushx=r.choice([["main"],["main:new"],["--all"],["--tags"],["+main~1:main"],["--delete","main"],["--dry-run","main"],["--porcelain","main"],["-v","main"],["--atomic","main","main:z"]])
    for cl,be,n in ((GIT,GIT,"g"),(NG,GIT,"n"),(GIT,NG,"b")):
        d=os.path.join(top,n); os.mkdir(d); root=os.path.join(d,"srv"); shutil.copytree(base,root,symlinks=True); r.setstate(seqr); shutil.copytree(w,os.path.join(d,"pw"),symlinks=True)
        s=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); s.daemon_threads=True; s.log=[]; s.berr=[]; s.root=root; s.env=e; s.backend=be; s.dumb=dumb; s.user=user; s.err=err; s.rcode=rcode; s.rhost=rhost
        th=threading.Thread(target=s.serve_forever,kwargs={"poll_interval":.03}); th.start(); out=[]
        def norm(b): return b.replace(str(s.server_port).encode(),b"PORT").replace(("/%s/"%n).encode(),b"/g/") if isinstance(b,bytes) else b
        ee=dict(e); u=p=""
        if user: u,p=user.decode().split(":",1)
        a=os.path.join(d,"ask"); open(a,"w").write('#!/bin/sh\necho "$1" | sed "s/:[0-9]*/:PORT/" >>"%s/asked"\ncase "$1" in User*) echo "%s";; *) echo "%s";; esac\n'%(d,u,p)); os.chmod(a,0o755)
        hp=os.path.join(d,"hlp"); open(hp,"w").write('#!/bin/sh\necho "== $1" >>"%s/helped"; sort | sed "s/:[0-9]*$/:PORT/" >>"%s/helped"\n[ "$1" = get ] && printf "username=%s\\npassword=%s\\n"\nexit 0\n'%(d,d,u,p if how!="wrong" else "bad")); os.chmod(hp,0o755)
        host="127.0.0.1:%d"%s.server_port; ui=""
        from urllib.parse import quote
        if how=="url": ui="%s:%s@"%(quote(u,""),quote(p,""))
        if how=="url-user": ui=quote(u,"")+"@"; ee["GIT_ASKPASS"]=a
        if how=="askpass": ee["GIT_ASKPASS"]=a
        oo=list(o)
        if how in("helper","wrong"): oo+=["-c","credential.helper="+hp]
        if how=="store": st=os.path.join(d,"st"); open(st,"w").write("http://%s:%s@%s\n"%(quote(u,""),quote(p,""),host.replace(":","%3a"))); os.chmod(st,0o600); oo+=["-c","credential.helper=store --file="+st]
        url="http://%s%s%s%s"%(ui,host,"/r" if redir else "",path)
        def step(name,args,cwd):
            s.log.clear(); q=run(cl,oo+args,cwd,ee); lg=[tuple(norm(z.encode()) if z else z for z in x) for x in s.log]
            if dumb: lg=sorted(set(map(str,lg)))
            out.append((name+" "+" ".join(args).replace(host,"HOST"),q[0],norm(q[1]),norm(q[2]),lg if be==GIT or cl==GIT else None))
        try:
            step("",["ls-remote"]+lsx+[url],d)
            step("",["clone"]+ex+[url,"c"],d)
            c=os.path.join(d,"c")
            if os.path.isdir(c):
                q=run(GIT,["for-each-ref"],c,e); out.append(("refs",)+q); f=run(GIT,["fsck","--full"],c,e); out.append(("fsck",f[0],b"",f[2]))
                if kind!="loose" or r.random()<.5:
                    pw=os.path.join(d,"pw"); open(os.path.join(pw,"zz"),"w").write("z%d\n"%seed); run(GIT,["add","-A"],pw,e); run(GIT,["commit","-q","-m","zz"],pw,e); run(GIT,["push","-q",os.path.join(root,"x.git"),"main"],pw,e); run(GIT,["update-server-info"],os.path.join(root,"x.git"),e)
                    step("",["fetch"]+r.choice([[],["--prune"],["-v"],["--tags"],["--dry-run"]]),c); out.append(("refs",)+run(GIT,["for-each-ref"],c,e))
            pw=os.path.join(d,"pw"); open(os.path.join(pw,"yy"),"w").write("y%d\n"%seed); run(GIT,["add","-A"],pw,e); run(GIT,["commit","-q","-m","yy"],pw,e)
            step("",["push",url]+pushx,pw); out.append(("srv",)+run(GIT,["for-each-ref"],os.path.join(root,"x.git"),e)); 
        finally: s.shutdown(); s.server_close(); th.join()
        for f in ("asked","helped"):
            f1=os.path.join(d,f); out.append((f,0,norm(open(f1,"rb").read()) if os.path.exists(f1) else b"",b""))
        res.append(out)
    ans=[]
    info="dumb=%s user=%s how=%s redir=%s/%s/%s err=%s fmt=%s kind=%s"%(dumb,user,how,redir,rcode,rhost,err,fmt,kind)
    for nm,other in (("client",res[1]),("backend",res[2])):
        if nm=="backend" and dumb: continue
        for x,y in zip(res[0],other):
            if x!=y:
                k=[("status","stdout","stderr","requests")[i-1] for i in range(1,len(x)) if x[i]!=y[i]]; ans.append((nm,seed,info,x,y,k)); break
    if not ans: shutil.rmtree(top)
    return ans
bad=[]
with ThreadPoolExecutor(W) as p:
    for x in p.map(one,range(SEED,SEED+N)): bad+=x
cnt=collections.Counter("%s %s %s"%(b[0],re.sub(r"^ ","",b[3][0]).split(" ")[0] if not b[3][0].startswith(" -c") else next((w for w in b[3][0].split() if w in("ls-remote","clone","fetch","push")),"?"),",".join(b[5])) for b in bad)
for nm,s,i,x,y,k in bad[:SHOW]:
    print(nm,"seed",s,i,"|",x[0][:200])
    for j in range(1,len(x)):
        if x[j]!=y[j]: print("   git ",repr(x[j])[:CHARS]); print("   ngit",repr(y[j])[:CHARS])
for k,v in cnt.most_common(12): print("%4d %s"%(v,k))
print("httppeer: %d seeds, %d differ; %s; kept in %s"%(N,len(bad)," ".join(str(b[1]) for b in bad[:14]),TOP)); sys.exit(bool(bad))
