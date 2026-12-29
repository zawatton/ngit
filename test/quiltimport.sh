#!/bin/sh
# Compare quiltimport with git: quiltimport.sh NGIT
# Each case is "setup ;; command"; $G is the program under test.
case $1 in /*) NGIT=$1 ;; *) NGIT=$PWD/${1:?usage: quiltimport.sh NGIT} ;; esac
top=$(mktemp -d) || exit 1
trap 'rm -rf "$top"' EXIT
export HOME="$top" LC_ALL=C TZ=UTC GIT_CONFIG_NOSYSTEM=1 GIT_AUTHOR_NAME=A GIT_AUTHOR_EMAIL=a@x \
  GIT_COMMITTER_NAME=C GIT_COMMITTER_EMAIL=c@x GIT_AUTHOR_DATE='1700000000 +0900' \
  GIT_COMMITTER_DATE='1700000100 +0900'
unset GIT_CONFIG_GLOBAL GIT_DIR GIT_WORK_TREE QUILT_PATCHES QUILT_SERIES
git config --global init.defaultBranch main

start() {
  git init -q . && seq 1 40 >f && git add . && git commit -qm base
  for i in 1 2 3; do
    sed -i "$((i * 10))s/.*/L$i/" f; echo "n$i" >"new$i"; git add .
    GIT_AUTHOR_NAME="Au$i" git commit -qm "sub$i" -m "body $i"
  done
  mkdir patches
}
R() { git reset -q --hard HEAD~1; }
pat() {
  printf '%s\n\n' "$1"; shift
  for l; do printf '%s\n' "$l"; done
  printf '\n bod  \n\n---\n f | 1\n\n'; git diff HEAD~1; echo --
}
run() { # PROGRAM NAME SETUP COMMAND
  mkdir -p "$top/$2/w" && cd "$top/$2/w" || exit 1
  { start; eval "$3"; } >/dev/null 2>&1
  G=$1
  (eval "$4") >"$top/$2/out" 2>"$top/$2/err" </dev/null
  echo "status $?" >>"$top/$2/out"
  cd "$top/$2/w" || exit 1
  # A patch without a date gets the time of the run.
  { git log --format='%T %an %ae %ad%n%B' --date=format:%Y | sed 's/ 20[3-9][0-9]$/ now/; s/ 202[4-9]$/ now/'
    git reflog | cut -d' ' -f2-; git status --porcelain; ls .git/rebase-apply; } >>../out 2>&1
  sed "s#$top/$2#TOP#g" ../out ../err >"$top/$2.txt"
}

count=0 bad=0
while IFS= read -r line; do
  [ -n "$line" ] || continue
  count=$((count + 1))
  setup=${line%% ;; *} command=${line#* ;; }
  run git "git$count" "$setup" "$command"
  run "$NGIT" "ngit$count" "$setup" "$command"
  if ! cmp -s "$top/git$count.txt" "$top/ngit$count.txt"; then
    bad=$((bad + 1)); printf 'case %s: %s\n' "$count" "$line"
    diff "$top/git$count.txt" "$top/ngit$count.txt" | head -20
  fi
done <<'CASES'
pat 'subj' 'From: S G <s@g>' >patches/one; echo one >patches/series; R ;; printf 'bad\nP Q <p@q>\nZ <z@z>\n' | $G quiltimport
pat 'subj' >patches/one.patch; echo one.patch >patches/series; R ;; printf 'bad\nP Q <p@q>\nZ <z@z>\n' | $G quiltimport
pat 'subj' >patches/one.patch; echo one.patch >patches/series; R ;; $G quiltimport --author 'X Y <x@y>'
pat 'subj' >patches/one.patch; echo one.patch >patches/series; R ;; $G quiltimport --author 'X Y'
pat 'subj' >patches/one.patch; echo one.patch >patches/series; R ;; echo 'P Q <p@q>' | $G quiltimport
git diff HEAD~1 >patches/a.b.patch; echo a.b.patch >patches/series; R ;; $G quiltimport --author 'X Y <x@y>'
git diff HEAD~1 >patches/a.diff; echo a.diff >patches/series; R ;; $G quiltimport --author='X Y <x@y>' --dry-run
git format-patch -q -3 -o patches; ls patches | grep patch >patches/series; git reset -q --hard HEAD~3 ;; $G quiltimport
git format-patch -q -3 -o patches; ls patches | grep patch >patches/series; git reset -q --hard HEAD~3 ;; $G quiltimport -n
git format-patch -q -3 -o patches; (echo '# head'; echo; ls patches | grep patch | sed 's/$/ # note/') >s; git reset -q --hard HEAD~3 ;; $G quiltimport --series s
git format-patch -q -3 -o patches; ls patches | grep patch >patches/series; git reset -q --hard HEAD~2 ;; $G quiltimport; ls -A .git | grep -i -e rebase -e quilt
git format-patch -q -1 -p --no-prefix -o patches; ls patches | grep patch | sed 's/$/ -p0/' >patches/series; R ;; $G quiltimport
git format-patch -q -1 -o patches; ls patches | grep patch | sed 's/$/ -p1 -R/' >patches/series; R ;; $G quiltimport
git format-patch -q -1 -o patches; ls patches | grep patch | sed 's/$/ -px/' >patches/series; R ;; $G quiltimport
git format-patch -q -1 -o patches; (echo nope; ls patches | grep patch) >patches/series; R ;; $G quiltimport
R ;; $G quiltimport; $G quiltimport --patches nodir; $G quiltimport --series none
git format-patch -q -1 -o patches; ls patches | grep patch >patches/series; R; echo dirty >>f ;; $G quiltimport
git format-patch -q -1 -o patches; ls patches | grep patch >patches/series; R; echo z >z; git add z ;; $G quiltimport
git format-patch -q -1 -o patches; ls patches | grep patch >patches/series; R; mkdir d; cd d ;; $G quiltimport; $G quiltimport --patches ../patches
git format-patch -q -1 -o patches; sed -i 's/^Subject: .*/Subject: [PATCH] [foo] [bar] baz/' patches/0*; ls patches | grep patch >patches/series; R ;; $G quiltimport
git format-patch -q -1 -o patches; sed -i 's/^Subject: .*/Subject: [PATCH] [foo] [bar] baz/' patches/0*; ls patches | grep patch >patches/series; R ;; $G quiltimport --keep-non-patch
git format-patch -q -1 -o patches; sed -i 's/^Subject: .*/Subject: x\n y  z/; s/^---$/\n\n  body  \n\n\nmore\n\n---/' patches/0*; ls patches | grep patch >patches/series; R ;; $G quiltimport
mkdir patches/sub; git format-patch -q -1 -o patches/sub; echo "sub/$(ls patches/sub)" >patches/series; R ;; $G quiltimport
git format-patch -q -1 -o patches; ls patches | grep patch >patches/series; R ;; QUILT_PATCHES=nope $G quiltimport; QUILT_PATCHES=patches QUILT_SERIES=patches/series $G quiltimport
git format-patch -q -1 -o patches; ls patches | grep patch >patches/series; R; printf '#!/bin/sh\necho hook\nexit 1\n' >.git/hooks/pre-commit; cp .git/hooks/pre-commit .git/hooks/applypatch-msg; cp .git/hooks/pre-commit .git/hooks/pre-applypatch; chmod +x .git/hooks/* ;; $G quiltimport
echo hi >patches/one; echo one >patches/series; R ;; $G quiltimport --author 'X Y <x@y>'
: >patches/one; echo one >patches/series; R ;; $G quiltimport --author 'X Y <x@y>'
pat 'subj' 'From: S G <s@g>' >patches/one; echo one >patches/series; R; git checkout -q --detach ;; printf 'bad\nP Q <p@q>\nZ <z@z>\n' | $G quiltimport
pat 'subj' 'From: S G <s@g>' 'Date: Mon, 1 Feb 2021 10:00:00 +0200' >patches/one; printf 'one\none\n' >patches/series; R ;; printf 'bad\nP Q <p@q>\nZ <z@z>\n' | $G quiltimport; git status --porcelain
git mv f F2; sed -i 3s/.*/zz/ F2; git commit -qam ren; git format-patch -q -1 -o patches; ls patches | grep patch >patches/series; R ;; $G quiltimport
printf 'a\0b' >bin; git add bin; git commit -qm bin; git format-patch -q -1 -o patches; ls patches | grep patch >patches/series; R ;; $G quiltimport
git format-patch -q -1 -o patches; sed -i 's/$/\r/' patches/0*; ls patches | grep patch >patches/series; R ;; $G quiltimport
git format-patch -q -1 -o patches; ls patches | grep patch | sed 's/$/\t-p1/' >patches/series; R ;; $G quiltimport
git format-patch -q -1 -o patches; ls patches | grep patch | tr -d '\n' >patches/series; R ;; $G quiltimport
git format-patch -q -1 -o patches; ls patches | grep patch >patches/series; R ;; $G quiltimport extra; $G quiltimport --auth; $G quiltimport --bogus; $G quiltimport -x; $G quiltimport -h
git format-patch -q -1 -o patches; ls patches | grep patch >patches/series; R; git checkout -q --orphan new; git rm -rfq --cached . ;; $G quiltimport
CASES
echo "quiltimport: $count cases, $bad differences"
[ "$bad" = 0 ]
