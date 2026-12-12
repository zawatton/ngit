#!/bin/sh
# Compare option values, output, and complete stored/worktree results.
# Usage: TMPDIR=/outside/repository sh test/missing-options.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d) || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE='1700000100 +0000' GIT_COMMITTER_DATE='1700000200 +0000'
mkdir -p "$HOME" "$XDG_CONFIG_HOME" "$out/fixtures" || exit 1
ngit="$root/bin/ngit"
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo 'missing-options: TMPDIR must be outside a repository'
  exit 1
fi

make_names() {
  dst=$1
  git init -q -b main "$dst" || exit 1
  (cd "$dst" && git config user.name Test && git config user.email test@example.com &&
    printf 'c1\n' > a && git add a && git commit -q -m c1 && git branch c1 HEAD &&
    printf 'c2\n' >> a && git add a && git commit -q -m c2 && git branch c2 HEAD &&
    printf 'c3\n' >> a && git add a && git commit -q -m c3 && git branch c3 HEAD &&
    git checkout -q -b side && printf 'side\n' > side && git add side && git commit -q -m side &&
    git checkout -q main && printf 'c4\n' >> a && git add a && git commit -q -m c4 && git branch c4 HEAD &&
    printf 'c5\n' >> a && git add a && git commit -q -m c5 && git branch c5 HEAD &&
    git update-ref refs/remotes/origin/topic c4 &&
    git tag light-one c2 && git tag light-two c4 &&
    git tag -a ann-one c3 -m ann-one && git tag -a ann-two c5 -m ann-two &&
    git tag -a release/1 c4 -m release) || exit 1
}
make_names "$out/fixtures/names"
cp -R "$out/fixtures/names" "$out/fixtures/no-tags" || exit 1
git -C "$out/fixtures/no-tags" tag -d light-one light-two ann-one ann-two release/1 >/dev/null || exit 1
cp -R "$out/fixtures/names" "$out/fixtures/objects" || exit 1
git -C "$out/fixtures/objects" gc --prune=now >/dev/null 2>&1 || exit 1
packed_oid=$(git -C "$out/fixtures/objects" rev-parse HEAD:a) || exit 1
git -C "$out/fixtures/objects" cat-file blob "$packed_oid" >"$out/packed-blob" || exit 1
python3 - "$out/fixtures/objects" "$packed_oid" "$out/packed-blob" <<'PY'
import pathlib, sys, zlib
repo, oid, blobfile = sys.argv[1:]
data=pathlib.Path(blobfile).read_bytes()
raw=b'blob '+str(len(data)).encode()+b'\0'+data
path=pathlib.Path(repo)/'.git'/'objects'/oid[:2]/oid[2:]
path.parent.mkdir(parents=True,exist_ok=True)
path.write_bytes(zlib.compress(raw))
PY
cp -R "$out/fixtures/names" "$out/fixtures/loose" || exit 1
printf '\000\377nonref\n' | git -C "$out/fixtures/loose" hash-object -w --stdin >/dev/null || exit 1
git init -q "$out/fixtures/empty" || exit 1

# The shared main fixture carries a five-commit main line and one divergent
# side commit; merge/ff/pick variants below isolate each mutating operation.
cp -R "$out/fixtures/names" "$out/fixtures/main" || exit 1
cp -R "$out/fixtures/main" "$out/fixtures/merge" || exit 1
cp -R "$out/fixtures/main" "$out/fixtures/ff" || exit 1
(cd "$out/fixtures/ff" && git branch -D side >/dev/null && git checkout -q -b side main && printf 'ahead\n' >> a && git add a && git commit -q -m ahead && git checkout -q main) || exit 1

git init -q -b main "$out/fixtures/pick" || exit 1
(cd "$out/fixtures/pick" && git config user.name Test && git config user.email test@example.com &&
  printf 'base\n' > a && git add a && git commit -q -m base &&
  git checkout -q -b empty-msg && printf 'empty message change\n' > a && git add a &&
  git -c user.name=Test -c user.email=test@example.com commit -q --allow-empty-message -m '' &&
  git checkout -q main && git checkout -q -b has-msg && printf 'positive message change\n' > a && git add a && git commit -q -m positive &&
  git checkout -q main) || exit 1
cp -R "$out/fixtures/pick" "$out/fixtures/empty-tree" || exit 1
(cd "$out/fixtures/empty-tree" && git checkout -q -b empty-tree && git commit -q --allow-empty --allow-empty-message -m '' && git checkout -q main) || exit 1
cp -R "$out/fixtures/main" "$out/fixtures/stash" || exit 1
(cd "$out/fixtures/stash" && for n in 1 2 3; do printf 'stash %s\n' "$n" >> a; git stash push -qm "stash-$n"; done) || exit 1

git init -q -b main "$out/fixtures/stage" || exit 1
(cd "$out/fixtures/stage" && git config user.name Test && git config user.email test@example.com &&
  printf 'a\n' > a && printf 'b\n' > b && mkdir dir && printf 'c\n' > dir/c &&
  printf 'exec\n' > exec && chmod +x exec && ln -s a link && git add -A && git commit -q -m stage) || exit 1
printf 'new\n' > "$out/fixtures/stage/new" || exit 1
cp -R "$out/fixtures/stage" "$out/fixtures/stage-ignored" || exit 1
printf 'ignored\n' > "$out/fixtures/stage-ignored/.gitignore" || exit 1
printf 'ignored payload\n' > "$out/fixtures/stage-ignored/ignored" || exit 1
cp -R "$out/fixtures/stage" "$out/fixtures/stage-dirty" || exit 1
(cd "$out/fixtures/stage-dirty" && printf 'changed a\n' > a && rm b && printf 'changed c\n' > dir/c) || exit 1
cp -R "$out/fixtures/stage" "$out/fixtures/stage-lock" || exit 1
cp -R "$out/fixtures/stage-dirty" "$out/fixtures/stage-dirty-lock" || exit 1
printf 'held by test\n' > "$out/fixtures/stage-lock/.git/index.lock" || exit 1
printf 'held by test\n' > "$out/fixtures/stage-dirty-lock/.git/index.lock" || exit 1

make_blame() {
  dst=$1 clean=$2
  git init -q -b main "$dst" || exit 1
  (cd "$dst" && git config user.name Committer && git config user.email committer@example.com &&
    printf 'one\ntwo\nthree\nfour\nfive\n' > a && git add a &&
    GIT_AUTHOR_NAME=Author GIT_AUTHOR_EMAIL=author@example.com git commit -q -m first &&
    sed 's/^two$/TWO/' a > copy && mv copy a && git add a &&
    GIT_AUTHOR_NAME=Second GIT_AUTHOR_EMAIL=second@example.com git commit -q -m second &&
    sed 's/^four$/needle FOUR/' a > copy && mv copy a && git add a &&
    GIT_AUTHOR_NAME=Third GIT_AUTHOR_EMAIL=third@example.com git commit -q -m third) || exit 1
  if [ "$clean" = dirty ]; then printf 'working tree line\n' >> "$dst/a" || exit 1; fi
}
make_blame "$out/fixtures/blame-clean" clean
make_blame "$out/fixtures/blame" dirty

pass=0 fail=0 serial=0
snapshot() {
  repo=$1 dest=$2
  mkdir -p "$dest" || exit 1
  (cd "$repo" && git show-ref --head 2>/dev/null || :) >"$dest/refs"
  (cd "$repo" && git symbolic-ref -q HEAD || :) >"$dest/symbolic-head"
  (cd "$repo" && git ls-files -s -v -z) >"$dest/index" 2>"$dest/index.err"; ir=$?
  (cd "$repo" && git ls-files --resolve-undo --stage -z) >"$dest/resolve-undo" 2>"$dest/resolve-undo.err"; ur=$?
  if [ -d "$(dirname "$repo")/linked" ]; then
    git -C "$(dirname "$repo")/linked" ls-files -s -v -z >"$dest/linked-index" 2>"$dest/linked-index.err"; lir=$?
    git -C "$(dirname "$repo")/linked" ls-files --resolve-undo --stage -z >"$dest/linked-resolve-undo" 2>"$dest/linked-resolve-undo.err"; lur=$?
  else
    : >"$dest/linked-index"; : >"$dest/linked-index.err"; lir=0
    : >"$dest/linked-resolve-undo"; : >"$dest/linked-resolve-undo.err"; lur=0
  fi
  (cd "$repo" && git cat-file --batch-all-objects --batch </dev/null) >"$dest/objects" 2>"$dest/objects.err"; orc=$?
  (cd "$repo" && git config --local --null --list) >"$dest/config" 2>"$dest/config.err"; cr=$?
  for ref in HEAD ORIG_HEAD FETCH_HEAD MERGE_HEAD CHERRY_PICK_HEAD REVERT_HEAD AUTO_MERGE; do
    (cd "$repo" && git rev-parse --verify "$ref" 2>/dev/null || :) | sed "s/^/$ref /"
  done >"$dest/pseudorefs"
  (cd "$repo" && git worktree list --porcelain) >"$dest/worktree-porcelain" 2>"$dest/worktree-porcelain.err"; wpr=$?
  (cd "$repo" && git worktree list) >"$dest/worktree-list" 2>"$dest/worktree-list.err"; wlr=$?
  # Git supplies the stored state; Python adds a byte-safe inventory of the
  # checked-out files and Git's worktree administration metadata.
  python3 - "$repo" "$(dirname "$repo")/linked" "$dest/tree" "$dest/admin" <<'PY'
import hashlib, os, pathlib, stat, sys
repo, linked, tree_out, admin_out = sys.argv[1:]
def inventory(root, exclude_git=False):
    result=[]
    if not os.path.exists(root): return result
    for base, dirs, files in os.walk(root, topdown=True, followlinks=False):
        relbase=os.path.relpath(base, root)
        if exclude_git and relbase == '.': dirs[:] = [d for d in dirs if d != '.git']
        dirs.sort(); files.sort()
        for name in dirs + files:
            p=os.path.join(base,name); rel=os.path.relpath(p,root)
            if exclude_git and rel == '.git': continue
            st=os.lstat(p); mode=stat.S_IMODE(st.st_mode)
            if stat.S_ISLNK(st.st_mode): payload=os.readlink(p).encode('utf-8','surrogateescape')
            elif stat.S_ISREG(st.st_mode): payload=pathlib.Path(p).read_bytes()
            else: payload=b''
            result.append((rel, stat.S_IFMT(st.st_mode), mode, hashlib.sha256(payload).hexdigest()))
    return result
with open(tree_out,'w',encoding='utf-8') as f:
    f.write(repr((inventory(repo,True), inventory(linked,True))))
with open(admin_out,'w',encoding='utf-8') as f:
    for label,path in (('.git-pointer',os.path.join(repo,'.git')),
                       ('linked-dotgit-pointer',os.path.join(linked,'.git'))):
        if os.path.isfile(path):
            f.write(repr((label,pathlib.Path(path).read_bytes().hex()))+'\n')
    gitdir=os.path.realpath(os.path.join(repo, '.git'))
    common=os.path.realpath(os.path.join(gitdir, 'commondir')) if os.path.isfile(os.path.join(gitdir,'commondir')) else gitdir
    roots=[('gitdir',gitdir),('common',common)]
    seen=set()
    for label,base in roots:
        f.write(label+'\n')
        if not os.path.isdir(base): continue
        for cur,dirs,files in os.walk(base):
            dirs.sort()
            for name in sorted(files):
                p=os.path.join(cur,name); rel=os.path.relpath(p,base)
                if not (name.endswith('.lock') or name in ('HEAD','gitdir','commondir','locked','config')): continue
                key=(label,rel)
                if key in seen: continue
                seen.add(key)
                try: data=pathlib.Path(p).read_bytes()
                except OSError: data=b'<unreadable>'
                f.write(repr((rel, data.hex()))+'\n')
PY
  printf '%s %s %s %s %s %s %s %s\n' "$ir" "$ur" "$orc" "$cr" "$wpr" "$wlr" "$lir" "$lur" >"$dest/status"
}
check() {
  label=$1 fixture=$2; shift 2
  serial=$((serial + 1)); pair="$out/case-$serial"; repo="$pair/repo"
  mkdir -p "$pair" || exit 1
  cp -R "$out/fixtures/$fixture" "$repo" || exit 1
  git -C "$repo" config user.name Test && git -C "$repo" config user.email test@example.com || exit 1
  git -C "$repo" "$@" </dev/null >"$pair/go" 2>"$pair/ge"; gr=$?
  if [ "${1-}" = worktree ] && [ "${2-}" = add ]; then
    git -C "$repo" worktree list >"$pair/glist" 2>"$pair/gliste"; glr=$?
    git -C "$repo" worktree list --porcelain >"$pair/glistp" 2>"$pair/glistpe"; glpr=$?
  else
    : >"$pair/glist"; : >"$pair/gliste"; : >"$pair/glistp"; : >"$pair/glistpe"
    glr=0; glpr=0
  fi
  snapshot "$repo" "$pair/gs"; gs=$?
  rm -rf "$repo" "$pair/linked" || exit 1
  cp -R "$out/fixtures/$fixture" "$repo" || exit 1
  git -C "$repo" config user.name Test && git -C "$repo" config user.email test@example.com || exit 1
  "$ngit" -C "$repo" "$@" </dev/null >"$pair/no" 2>"$pair/ne"; nr=$?
  if [ "${1-}" = worktree ] && [ "${2-}" = add ]; then
    "$ngit" -C "$repo" worktree list >"$pair/nlist" 2>"$pair/nliste"; nlr=$?
    "$ngit" -C "$repo" worktree list --porcelain >"$pair/nlistp" 2>"$pair/nlistpe"; nlpr=$?
  else
    : >"$pair/nlist"; : >"$pair/nliste"; : >"$pair/nlistp"; : >"$pair/nlistpe"
    nlr=0; nlpr=0
  fi
  snapshot "$repo" "$pair/ns"; ns=$?
  if [ "$gr" = "$nr" ] && cmp -s "$pair/go" "$pair/no" && cmp -s "$pair/ge" "$pair/ne" && \
     [ "$gs" = "$ns" ] && [ "$glr" = "$nlr" ] && [ "$glpr" = "$nlpr" ] && \
     cmp -s "$pair/glist" "$pair/nlist" && cmp -s "$pair/gliste" "$pair/nliste" && \
     cmp -s "$pair/glistp" "$pair/nlistp" && cmp -s "$pair/glistpe" "$pair/nlistpe" && \
     diff -qr "$pair/gs" "$pair/ns" >/dev/null; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); printf 'FAIL %s (exit %s/%s)\n' "$label" "$gr" "$nr"
    diff -u "$pair/go" "$pair/no" || :
    diff -u "$pair/ge" "$pair/ne" || :
    diff -u "$pair/glist" "$pair/nlist" || :
    diff -u "$pair/glistp" "$pair/nlistp" || :
    diff -ru "$pair/gs" "$pair/ns" || :
  fi
}

# Parent harness provides check LABEL FIXTURE COMMAND ARGS... and case names.
check 'describe contains root' names describe --contains c1
check 'describe contains before tag' names describe --contains c2
check 'describe contains tagged commit' names describe --contains c3
check 'describe contains tip' names describe --contains c5
check 'describe contains annotated tag operands peel' names describe --contains c3 ann-one c4 release/1
check 'describe contains excludes annotated' names describe --contains --exclude='ann-*' c1
check 'describe contains excludes all candidates' names describe --contains --exclude='*' c1
check 'describe contains two operands' names describe --contains c1 c2
check 'describe contains on no-tags repository' no-tags describe --contains c1
check 'describe exclude annotated tags' names describe --exclude='ann-*' c5
check 'describe exclude lightweight tags' names describe --tags --exclude='light-*' c5
check 'describe match release tags' names describe --match='release/*' c5
check 'describe match excludes all tags' names describe --match='no-match-*' c5
check 'describe tags on untagged root' names describe --tags c1
check 'describe on untagged root' names describe c1
check 'describe match before exclude' names describe --match='release/*' --exclude='ann-*' c5
check 'describe exclude before match' names describe --exclude='ann-*' --match='release/*' c5
check 'describe excludes multiple negative patterns' names describe --exclude='ann-*' --exclude='release/*' c5
check 'cat-file batch all default check' objects cat-file --batch-all-objects --batch-check
check 'cat-file batch all positional operand' objects cat-file --batch-all-objects --batch-check unexpected
check 'cat-file batch all custom type size' objects cat-file --batch-all-objects --batch-check='%(objecttype) %(objectsize)'
check 'cat-file batch all custom rest literal' objects cat-file --batch-all-objects --batch-check='%% %(objectname)'
check 'cat-file batch all custom newline escape' objects cat-file --batch-all-objects --batch-check='%(objectname)%x09%n%q%%'
check 'cat-file batch all object contents' objects cat-file --batch-all-objects --batch
check 'cat-file batch all empty custom format' objects cat-file --batch-all-objects --batch-check=
check 'cat-file batch all loose only' loose cat-file --batch-all-objects --batch-check='%(objectname)'
check 'cat-file batch all empty object database' empty cat-file --batch-all-objects --batch-check
check 'cat-file batch all no mode' objects cat-file --batch-all-objects
check 'cat-file batch all duplicate modes' objects cat-file --batch-all-objects --batch --batch-check
check 'cat-file batch all invalid custom atom' objects cat-file --batch-all-objects --batch-check='%(not-an-atom)'
check 'cat-file batch all invalid custom atom empty database' empty cat-file --batch-all-objects --batch-check='%(not-an-atom)'
check 'cat-file batch all check packed and loose deduplicated' objects cat-file --batch-all-objects --batch-check='%(objectname) %(objectsize)'
check 'describe contains all refs' names describe --contains --all c1
check 'describe contains all refs and tags' names describe --contains --all --tags c1
check 'describe contains no operand defaults HEAD' names describe --contains
check 'describe contains multiple match patterns' names describe --contains --match='release/*' --match='ann-*' c1
check 'describe contains multiple excludes' names describe --contains --exclude='ann-*' --exclude='light-*' c1
check 'describe contains all ignores tag filters' names describe --contains --all --match='never-*' --exclude='*' c1
check 'cat-file batch all custom rest atom' objects cat-file --batch-all-objects --batch-check='%(objectname) %(rest)'
check 'cat-file batch all format percent escape' objects cat-file --batch-all-objects --batch-check='%%%(objectname)'
check 'cat-file batch all custom atom in contents header' objects cat-file --batch-all-objects --batch='%(objectname) %(objecttype) %(objectsize)'
check 'cat-file batch all packed and loose disk sizes' objects cat-file --batch-all-objects --batch-check='%(objectname) %(objectsize:disk)'
check 'cat-file batch all delta base placeholders' objects cat-file --batch-all-objects --batch-check='%(objectname) %(deltabase)'
# Git porcelain option mutation checks for the coordinator's shared harness.
check 'worktree add default lock reason' main worktree add --lock ../linked
check 'worktree add custom lock reason separate' main worktree add --lock --reason maintenance ../linked
check 'worktree add custom lock reason equals' main worktree add --lock --reason=maintenance ../linked
check 'worktree add padded lock reason preserves bytes' main worktree add --lock --reason '   maintenance   ' ../linked
check 'worktree add multiline lock reason' main worktree add --lock --reason 'line one
line two' ../linked
check 'worktree add quoted lock reason' main worktree add --lock --reason 'say "hello"' ../linked
check 'worktree add tabbed lock reason' main worktree add --lock --reason 'a	b' ../linked
check 'worktree add empty lock reason' main worktree add --lock --reason= ../linked
check 'worktree add reason requires lock' main worktree add --reason maintenance ../linked
check 'worktree add missing reason operand' main worktree add --lock --reason
check 'worktree add lock after path operand' main worktree add ../linked --lock
check 'worktree add no-lock negation' main worktree add --no-lock ../linked
check 'worktree add lock then no-lock' main worktree add --lock --no-lock ../linked
check 'worktree add no-lock then lock' main worktree add --no-lock --lock ../linked
check 'worktree add locked detached tree' main worktree add --lock --detach ../linked HEAD

check 'merge separate message alias commits requested bytes' merge merge --no-ff --no-edit --message 'custom title' side
check 'merge equals message alias commits requested bytes' merge merge --no-ff --no-edit --message='custom title' side
check 'merge short message alias commits same bytes' merge merge --no-ff --no-edit -m 'custom title' side
check 'merge preserves nonempty message whitespace' merge merge --no-ff --no-edit -m ' leading and trailing  ' side
check 'merge long alias preserves nonempty whitespace' merge merge --no-ff --no-edit --message ' leading and trailing  ' side
check 'merge repeated separate messages' merge merge --no-ff --no-edit -m first --message second side
check 'merge into name distinct from main' merge merge --no-ff --no-edit --into-name release side
check 'merge into name matching main target' merge merge --no-ff --no-edit --into-name main side
check 'merge into name equals form' merge merge --no-ff --no-edit --into-name=release side
check 'merge into name respects suppress destination glob' merge -c 'merge.suppressDest=release/*' merge --no-ff --no-edit --into-name release/v1 side
check 'merge missing into name argument' merge merge --into-name
check 'merge missing message argument' merge merge --message
check 'merge into name retains fast forward' ff merge --into-name release side

check 'cherry pick allows empty source message' pick cherry-pick --allow-empty-message empty-msg
check 'cherry pick default accepts empty source message' pick cherry-pick empty-msg
check 'cherry pick option after revision' pick cherry-pick empty-msg --allow-empty-message
check 'cherry pick option with no-commit' pick cherry-pick --allow-empty-message -n empty-msg
check 'cherry pick option preserves positive message' pick cherry-pick --allow-empty-message has-msg
check 'cherry pick unknown plural option rejected' pick cherry-pick --allow-empty-messages empty-msg

check 'tag omit empty suppresses formatted empty newline' names tag --list --format= --omit-empty
check 'tag format with omit empty still creates positional name' names tag --format= --omit-empty new-format-tag
check 'tag omit empty no-format listing' names tag --list --omit-empty
check 'tag no omit empty retains formatted newline' names tag --format= --no-omit-empty
check 'tag omit empty preserves nonempty formatted output' names tag --format='%(refname:short)' --omit-empty
check 'tag omit empty with pattern' names tag --list --format= --omit-empty 'v*'
check 'tag omit empty with annotated contents format' names tag --format='%(contents)' --omit-empty
check 'tag omit empty removes blank dereferenced formats' names tag --list --format='%(*objectname)' --omit-empty
check 'tag omit empty preserves space-only format' names tag --list --format=' ' --omit-empty
check 'tag omit empty with columns filters blank formats' names tag --list --format= --omit-empty --column=always
check 'tag omit empty with no matching tags' names tag --list --format= --omit-empty 'missing*'

check 'stash list separator forwards missing n validation' stash stash list -- -n
check 'empty stash list separator missing n' main stash list -- -n
# git add --chmod and git blame --line-porcelain checks
check 'chmod equals form stages executable bit on new file' stage add --chmod=+x new
check 'chmod separate form stages executable bit on new file' stage add --chmod +x new
check 'chmod minus form stages non executable bit' stage add --chmod=-x exec
check 'chmod separate minus form' stage add --chmod -x exec
check 'chmod plus pathspec tracked' stage add --chmod=+x a
check 'chmod minus pathspec tracked executable' stage add --chmod=-x exec
check 'chmod all tracked and untracked via all' stage add --chmod=+x -A a new
check 'chmod update dirty tracked file' stage-dirty add --chmod=+x -u a
check 'chmod update pathspec and staged executable mode' stage-dirty add --chmod=-x -u a
check 'chmod all pathspec handles modified tracked' stage-dirty add --chmod=+x -A dir/c
check 'chmod update missing pathspec error' stage add --chmod=+x -u missing
check 'chmod update existing untracked path error' stage add --chmod=+x -u new
check 'chmod invalid value error' stage add --chmod=bad a
check 'chmod invalid upper case error' stage add --chmod=+X a
check 'chmod missing separate value error' stage add --chmod
check 'chmod dry run plus new file' stage add -n --chmod=+x new
check 'chmod dry run equals form tracked path' stage add -n --chmod=+x a
check 'chmod dry run update tracked path' stage-dirty add -n --chmod=+x -u a
check 'chmod verbose reports new file' stage add -v --chmod=+x new
check 'chmod symlink reports cannot chmod' stage add --chmod=+x link
check 'chmod error follows ignored path advisory' stage-ignored add --chmod=+x ignored link
check 'chmod ignored without explicit paths for all' stage add --chmod=+x -A
check 'chmod ignored without explicit paths for update' stage add --chmod=+x -u
check 'chmod update stages removal plus executable' stage-dirty add --chmod=+x -u
check 'chmod all stages removal plus executable' stage-dirty add --chmod=-x -A
check 'chmod existing index lock blocks new file before object write' stage-lock add --chmod=+x new
check 'chmod dry run existing index lock blocks new file' stage-lock add -n --chmod=+x new
check 'chmod existing index lock blocks changed tracked file before object write' stage-dirty-lock add --chmod=+x a
check 'chmod dry run existing index lock blocks changed tracked file' stage-dirty-lock add -n --chmod=+x a
check 'line porcelain full file' blame-clean blame --line-porcelain -- a
check 'line porcelain dirty file committed range' blame blame --line-porcelain -L 1,5 -- a
check 'line porcelain selected numeric range' blame blame --line-porcelain -L 2,4 -- a
check 'line porcelain selected plus range' blame-clean blame --line-porcelain -L 2,+2 -- a
check 'line porcelain selected regex range' blame-clean blame --line-porcelain -L /needle/ -- a
check 'line porcelain rejects zero line number' blame-clean blame --line-porcelain -L 0,1 -- a
check 'line porcelain rejects out of range start' blame-clean blame --line-porcelain -L 30,40 -- a

check 'line porcelain short option retains metadata' blame-clean blame --line-porcelain -s -- a
check 'line porcelain email selector' blame-clean blame --line-porcelain -e -- a
check 'line porcelain explicit revision' blame-clean blame --line-porcelain HEAD -- a
check 'line porcelain and whitespace option' blame blame --line-porcelain -w -L 1,5 -- a

printf 'missing-options: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
