#!/usr/bin/env python3
"""signpeer.py NGIT SEED COUNT [WORKERS]: real ssh/gpg signatures and a fake gpg; ngit against git."""
import os,random,shutil,subprocess,sys,tempfile,collections,re
from concurrent.futures import ThreadPoolExecutor
NG=os.path.abspath(sys.argv[1]); SEED=int(sys.argv[2]); N=int(sys.argv[3]); W=int(sys.argv[4]) if len(sys.argv)>4 else 4
SHOW=int(os.environ.get("SHOW","0")); CHARS=int(os.environ.get("CHARS","400")); GIT=shutil.which("git"); TOP=tempfile.mkdtemp(prefix="sp-",dir=os.environ.get("SPTMP"))
GPGH=os.path.join(TOP,"gh"); os.mkdir(GPGH,0o700)
def env(h):
    e={k:v for k,v in os.environ.items() if not k.startswith(("GIT_","SSH_","GPG"))}
    e.update(HOME=h,LC_ALL="C",TZ="UTC",GIT_CONFIG_NOSYSTEM="1",GIT_CONFIG_GLOBAL="/dev/null",GIT_AUTHOR_NAME="A",GIT_AUTHOR_EMAIL="a@x",GIT_COMMITTER_NAME="C",GIT_COMMITTER_EMAIL="c@x",GIT_AUTHOR_DATE="1700000000 +0000",GIT_COMMITTER_DATE="1700000000 +0000",GIT_EDITOR="true",GNUPGHOME=GPGH); return e
def run(exe,a,cwd,e,inp=None):
    try: p=subprocess.run([exe]+a,cwd=cwd,env=e,input=inp or b"",capture_output=True,timeout=90); return p.returncode,p.stdout,p.stderr
    except subprocess.TimeoutExpired: return "timeout",b"",b""
E0=env(TOP); GPG=shutil.which("gpg")
if GPG:
    subprocess.run([GPG,"--batch","--quiet","--passphrase","","--quick-gen-key","C <c@x>","ed25519","sign","never"],env=E0,capture_output=True)
    if b"C <c@x>" not in run(GPG,["-K"],TOP,E0)[1]: GPG=None
for k in("k1","k2"): subprocess.run(["ssh-keygen","-q","-t","ed25519","-N","","-C",k,"-f",os.path.join(TOP,k)],check=True)
pk=lambda k:open(os.path.join(TOP,k+".pub")).read()
open(TOP+"/allowed","w").write("c@x "+pk("k1")); open(TOP+"/allowed2","w").write('c@x namespaces="git",valid-before="20200101" '+pk("k1")+"z@x "+pk("k2")); open(TOP+"/revoked","w").write(pk("k1"))
FAKE=TOP+"/fakegpg"; open(FAKE,"w").write('''#!/bin/sh
printf '%s\n' "$*" | sed 's|/[^ ]*vtag[^ ]*|SIGFILE|g' >>"$HOME/fakelog"
case "$*" in *--verify*|*-Y*) cat >/dev/null; printf '%s' "$FAKEOUT"; echo "gpg: fake text" >&2; exit ${FAKERC:-0};; esac
cat >/dev/null; [ -n "$FAKEFAIL" ] && { echo "gpg: no key" >&2; exit 2; }
printf '\n[GNUPG:] SIG_CREATED D 1 8 00 1 X\n' >&2; printf -- '-----BEGIN PGP SIGNATURE-----\n\nfake\n-----END PGP SIGNATURE-----\n'
'''); os.chmod(FAKE,0o755)
F="0123456789ABCDEF0123456789ABCDEF01234567"
OUTS=["","[GNUPG:] GOODSIG 0123456789ABCDEF N <n@x>\n[GNUPG:] VALIDSIG %s 2020-01-01 1577836800 0 4 0 22 8 00 %s\n[GNUPG:] TRUST_ULTIMATE 0 pgp\n"%(F,F),"[GNUPG:] GOODSIG 0123456789ABCDEF N <n@x>\n[GNUPG:] TRUST_NEVER 0\n","[GNUPG:] BADSIG 0123456789ABCDEF N <n@x>\n","[GNUPG:] ERRSIG 0123456789ABCDEF 22 8 00 1577836800 9\n[GNUPG:] NO_PUBKEY 0123456789ABCDEF\n","[GNUPG:] EXPKEYSIG 0123456789ABCDEF N <n@x>\n","[GNUPG:] EXPSIG 0123456789ABCDEF N <n@x>\n","[GNUPG:] REVKEYSIG 0123456789ABCDEF N <n@x>\n","[GNUPG:] GOODSIG 01 A\n[GNUPG:] GOODSIG 02 B\n","[GNUPG:] GOODSIG 0123456789ABCDEF N <n@x>\n[GNUPG:] TRUST_MARGINAL 0 pgp\n","garbage\n"]
FM="%G?|%GS|%GK|%GF|%GP|%GT|%GG|%s"
def one(seed):
    r=random.Random(seed); top=os.path.join(TOP,str(seed)); os.mkdir(top); e=env(top); fmt=r.choice(["sha1"]*4+["sha256"]); mode=r.choice(["ssh","ssh","fake","fake"]+(["gpg"] if GPG else []))
    conf=[]
    def c(k,v): conf.append((k,v))
    if mode=="ssh":
        c("gpg.format","ssh"); c("user.signingKey",r.choice([TOP+"/k1",TOP+"/k1.pub","key::"+pk("k1").strip(),pk("k1").strip(),TOP+"/k2",TOP+"/none"]) if r.random()<.9 else "")
        if r.random()<.8: c("gpg.ssh.allowedSignersFile",r.choice([TOP+"/allowed"]*3+[TOP+"/allowed2",TOP+"/missing"]))
        if r.random()<.1: c("gpg.ssh.revocationFile",r.choice([TOP+"/revoked",TOP+"/missing"]))
        if r.random()<.1: c("gpg.ssh.program","/nonexistent")
    if mode=="fake":
        c(r.choice(["gpg.program","gpg.openpgp.program"]),FAKE)
        if r.random()<.4: c("user.signingKey","KEY1")
        if r.random()<.1: c("gpg.format",r.choice(["x509","bogus","openpgp"]))
    for k,p in(("commit.gpgSign",.2),("tag.gpgSign",.15),("tag.forceSignAnnotated",.1),("log.showSignature",.12),("merge.verifySignatures",.12)):
        if r.random()<p: c(k,r.choice(["true","true","false"]))
    if r.random()<.15: c("gpg.minTrustLevel",r.choice(["never","marginal","fully","ultimate","bad"]))
    S=lambda:r.choice([["-S"],["-S"],["--gpg-sign"],["--no-gpg-sign"],[],["-SKEYX"] if mode=="fake" else ["-S"]])
    def cmd():
        return r.choice([lambda:["commit","--allow-empty","-m","m%d"%r.randrange(9)]+S(),lambda:["commit","--allow-empty","-m","é body\n\nx"]+S(),lambda:["commit","--amend","--no-edit","--allow-empty"]+S(),
          lambda:["tag",r.choice(["-s","-s","-a","-f"]),"-m","tag msg","t%d"%r.randrange(3)],lambda:["tag","-u",r.choice(["KEYU",TOP+"/k2"]),"-m","u","u%d"%r.randrange(2)],lambda:["tag","--no-sign","-m","n","n1"],
          lambda:["merge","--no-edit",r.choice(["--no-ff","--ff","--verify-signatures","--no-verify-signatures","--squash"]),r.choice(["side","t0","t1","u0"])]+S(),lambda:["cherry-pick","side"]+S(),lambda:["revert","--no-edit","HEAD"]+S(),lambda:["rebase","-f","HEAD~1"]+S(),
          lambda:["verify-commit"]+r.choice([[],["-v"],["--raw"]])+[r.choice(["HEAD","HEAD~1","t0","nosuch","HEAD^{tree}"])],lambda:["verify-commit","HEAD","HEAD~1"],lambda:["verify-tag"]+r.choice([[],["-v"],["--raw"],["--format=%(refname) %(tag)"],["--format=%(contents:signature)"]])+[r.choice(["t0","t1","u0","HEAD","nosuch"])],lambda:["tag","-v"]+r.choice([[],["--format=%(tag)|"]])+[r.choice(["t0","t1","u0","n1","nosuch"])],
          lambda:["log","-3","--format="+FM]+r.choice([[],["--show-signature"],["--no-show-signature"]]),lambda:["show","--show-signature","-s","HEAD"],lambda:["show",r.choice(["t0","t1"])],lambda:["log","--show-signature","--oneline","-3"]+r.choice([[],["--graph"]]),lambda:["log","--pretty=raw","-2"],
          lambda:["for-each-ref","--format=%(refname) %(signature:grade)|%(signature:signer)|%(signature:key)|%(signature:fingerprint)|%(signature:primarykeyfingerprint)|%(signature:trustlevel)|%(contents:signature)"],lambda:["format-patch","-1","--stdout"],lambda:["commit-tree","HEAD^{tree}","-p","HEAD","-m","ct"]+r.choice([["-S"],[],["--no-gpg-sign"]]),
          lambda:["push"]+r.choice([["--signed"],["--signed=if-asked"],["--signed=true"],["--no-signed"],["--signed=bogus"]])+["../srv","HEAD:refs/heads/p%d"%r.randrange(3)],lambda:["cat-file","-p","HEAD"],lambda:["stash","list"]])()
    L=[cmd() for _ in range(r.randrange(4,12))]; fk=[(r.choice(OUTS),r.choice("0001"),"1" if r.random()<.1 else "") for _ in L]; srv=r.random()<.6; slop=r.random()<.3; res=[]
    for exe,n in((GIT,"g"),(NG,"n")):
        b=os.path.join(top,n); os.mkdir(b); d=b+"/r"; ee=env(b); run(GIT,["init","-q","-b","main","--object-format="+fmt,d],b,ee); run(GIT,["init","-q","--bare","--object-format="+fmt,b+"/srv"],b,ee)
        if srv: run(GIT,["config","receive.certNonceSeed","seed"],b+"/srv",ee)
        if slop: run(GIT,["config","receive.certNonceSlop","100"],b+"/srv",ee)
        for k,v in conf:
            run(GIT,["config",k,v],b+"/srv",ee) if k.startswith("gpg.") else None
        h=b+"/srv/hooks/pre-receive"; os.makedirs(os.path.dirname(h),exist_ok=True); open(h,"w").write('#!/bin/sh\necho "S=$GIT_PUSH_CERT_SIGNER K=$GIT_PUSH_CERT_KEY T=$GIT_PUSH_CERT_STATUS N=$GIT_PUSH_CERT_NONCE_STATUS C=${GIT_PUSH_CERT:+yes}"\n'); os.chmod(h,0o755)
        open(d+"/f","w").write("1\n"); run(GIT,["add","f"],d,ee); run(GIT,["commit","-q","-m","one"],d,ee); run(GIT,["switch","-q","-c","side"],d,ee); open(d+"/s","w").write("1\n"); run(GIT,["add","s"],d,ee)
        for k,v in conf: run(GIT,["config",k,v],d,ee)
        fe=dict(ee,FAKEOUT="",FAKERC="0"); run(GIT,["commit","-q","-m","side","-S"],d,fe); run(GIT,["switch","-q","main"],d,ee); open(d+"/f","a").write("2\n"); run(GIT,["commit","-qa","--no-gpg-sign","-m","two"],d,ee); out=[]
        def norm(x):
            if not isinstance(x,bytes): return x
            x=x.replace(b.encode(),b"BASE"); x=re.sub(rb"-----BEGIN (SSH|PGP) SIGNATURE-----.*?-----END (SSH|PGP) SIGNATURE-----",rb"SIG",x,flags=re.S) if mode=="gpg" else x
            x=re.sub(rb"/\S*?\.git_(signing|vtag)\w*|/tmp/\S+|\S*/\.?tmp\S*",b"TMPF",x)
            if mode=="gpg": x=re.sub(rb"\b[0-9a-f]{7,64}\b",b"H",x); x=re.sub(rb"Signature made .*",b"MADE",x)
            return x
        for a,(o,rc,fl) in zip(L,fk):
            q=run(exe,a,d,dict(ee,FAKEOUT=o,FAKERC=rc,FAKEFAIL=fl)); st=b"".join(run(GIT,z,d,ee)[1] for z in(["for-each-ref"],["log","--all","--no-show-signature","--format=%s%n%P%n%T"],["status","--porcelain"])); sv=run(GIT,["for-each-ref"],b+"/srv",ee)[1]
            hd=run(GIT,["cat-file","-p","HEAD"],d,ee)[1]; out.append((a,q[0],norm(q[1]),norm(q[2]),norm(st),norm(sv),norm(hd)))
        lg=b+"/fakelog"; out.append((["fakelog"],0,norm(open(lg,"rb").read()) if os.path.exists(lg) else b"",b"",b"",b"",b"")); res.append(out)
    for i,(x,y) in enumerate(zip(*res)):
        if x!=y: return seed,"mode=%s fmt=%s conf=%s"%(mode,fmt,[(k,v.replace(TOP,"T")[:30]) for k,v in conf]),L[:i],x,y,[("exit","stdout","stderr","state","server","HEAD")[j-1] for j in range(1,7) if x[j]!=y[j]]
    shutil.rmtree(top); return None
with ThreadPoolExecutor(W) as p: bad=[x for x in p.map(one,range(SEED,SEED+N)) if x]
if GPG: subprocess.run(["gpgconf","--homedir",GPGH,"--kill","all"],capture_output=True)
cnt=collections.Counter("%s: %s"%(b[3][0][0],",".join(b[5])) for b in bad)
for s,i,pre,x,y,k in bad[:SHOW]:
    print("seed",s,i,"| before:",[" ".join(z)[:40] for z in pre][-3:],"|"," ".join(x[0])[:160])
    for j in range(1,7):
        if x[j]!=y[j]: print("   git ",repr(x[j])[:CHARS]); print("   ngit",repr(y[j])[:CHARS])
for k,v in cnt.most_common(12): print("%4d %s"%(v,k))
print("signpeer: %d seeds, %d differ, gpg=%s; %s; kept in %s"%(N,len(bad),bool(GPG)," ".join(str(b[0]) for b in bad[:12]),TOP)); sys.exit(bool(bad))
