#!/bin/sh
# Compare Git and ngit on userdiff drivers: hunk headings and -W follow the
# diff=<driver> attribute and diff.<driver>.funcname/xfuncname, --word-diff
# follows the driver's word regex, diff.<driver>.binary decides binary.
# Fixtures are generated here; each check compares stdout, stderr and status.
# Usage: TMPDIR=/outside/repository sh test/diff-userdiff.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d) || exit 1
trap 'rm -rf "$out"' EXIT
export GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$HOME" "$XDG_CONFIG_HOME" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit"
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "diff-userdiff: $out is inside a repository; set TMPDIR elsewhere"
  exit 1
fi
pass=0 fail=0
check() { # check REPO ARGS...
  dir=$1; shift
  (cd "$dir" && git "$@") > "$out/go" 2> "$out/ge"; gr=$?
  (cd "$dir" && "$ngit" "$@") > "$out/no" 2> "$out/ne"; nr=$?
  if [ "$gr" = "$nr" ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL [$LC_ALL] ($dir) $* (rc $gr/$nr)"
    diff "$out/go" "$out/no" | head -8; diff "$out/ge" "$out/ne" | head -4
  fi
}
# One file per built-in driver: blocks that open with a line some driver
# treats as a function line, each followed by body lines; every second body
# line differs between the two sides, so each hunk shows its own heading.
gen() { # gen DIR
  python3 -I - "$1" <<'PY'
import os, sys
d = sys.argv[1]
drivers = "ada bash bibtex cpp csharp css dts elixir fortran fountain golang html java kotlin markdown matlab objc pascal perl php python ruby rust scheme tex default".split()
openers = [
 "int main(void) {", "static void helper(int a)", "public static void Main(string[] args)",
 "class Foo {", "namespace App", "    def method(self):", "def top():", "defmodule Mod do",
 "sub run {", "package Pkg;", "function foo() {", "fn render(x: u32) {", "pub struct S {",
 "func (r *R) Do() error {", "procedure Run is", "  function F return Integer is",
 "SUBROUTINE CALC(X)", "\\section{Intro}", "# Title", "<h1 class=x>Head</h1>",
 "@article{key2020,", "(define (square x)", "h1.title {", "&uart0 {", "INT. HOUSE - DAY",
 "function result = run(a)", "- (void)draw:(int)x", "@interface Foo : NSObject", "run_all()",
 "function build_it {", "    public int Size() {", "type T struct {", "end;"]
body = ["    alpha = 1;", "    beta = 2;", "    gamma = 3;", "    delta = 4;"]
for k, side in enumerate(("a", "b")):
    os.makedirs(os.path.join(d, side), exist_ok=True)
    for drv in drivers:
        lines = []
        for i, op in enumerate(openers):
            lines.append(op)
            for j, b in enumerate(body):
                lines.append(b if (j % 2 == 0 or k == 0) else "    changed_%d_%d = %d;" % (i, j, i * j))
        with open(os.path.join(d, side, "f-" + drv), "w") as f:
            f.write("\n".join(lines) + "\n")
PY
}
repo="$out/r"
gen "$out/src" || exit 1
mkdir "$repo" && git init -q "$repo" || exit 1
for f in "$out"/src/a/f-*; do n=${f##*/f-}; echo "f-$n diff=$n"; done > "$repo/.gitattributes"
cp "$out"/src/a/* "$repo"/ && (cd "$repo" && git add -A && git commit -qm old) || exit 1
cp "$out"/src/b/* "$repo"/ && (cd "$repo" && git commit -qam new) || exit 1
# Hand-written single-file cases.
cases="$out/cases"; mkdir "$cases" && git init -q "$cases" || exit 1
cd "$cases" || exit 1
printf '*.c diff=cc\n*.x diff=Cpp\n*.y diff=cpp\n*.n diff=nosuch\n*.s diff\n*.u -diff\n*.t diff=custom\n*.p diff=perl\n' > .gitattributes
mk() { # mk NAME OLD-TEXT NEW-TEXT
  printf "$2" > "$1"; git add "$1"; git commit -qm "$1" -- "$1" 2>/dev/null
  printf "$3" > "$1"
}
mk a.c 'Alpha one\nAlpha two\n  ws\nBeta one\nbody\nbody\nbody\nbody\n' 'Alpha one\nAlpha two\n  ws\nBeta one\nbody\nbody\nbody\nchanged\n'
mk a.x 'int f()\nbody\nbody\nbody\nbody\n' 'int f()\nbody\nbody\nbody\nchanged\n'
mk a.y 'int f()\nbody\nbody\nbody\nbody\n' 'int f()\nbody\nbody\nbody\nchanged\n'
mk a.n 'int f()\nbody\nbody\nbody\nbody\n' 'int f()\nbody\nbody\nbody\nchanged\n'
mk a.s 'int f()\nbody\nbody\nbody\nbody\n' 'int f()\nbody\nbody\nbody\nchanged\n'
mk a.u 'int f()\nbody\nbody\nbody\nbody\n' 'int f()\nbody\nbody\nbody\nchanged\n'
mk a.t 'Alpha 1  \nbody\nbody\nbody\nbody\n' 'Alpha 1  \nbody\nbody\nbody\nchanged\n'
mk crlf.t 'Alpha 1\r\nbody\r\nbody\r\nbody\r\nbody\r\n' 'Alpha 1\r\nbody\r\nbody\r\nbody\r\nchanged\r\n'
mk utf.t 'Alpha \303\251\303\251 \303\251\nbody\nbody\nbody\nbody\n' 'Alpha \303\251\303\251 \303\251\nbody\nbody\nbody\nchanged\n'
mk long.t 'Alpha 12345678901234567890123456789012345678901234567890123456789012345678901234567890XYZ\nbody\nbody\nbody\nbody\n' 'Alpha 12345678901234567890123456789012345678901234567890123456789012345678901234567890XYZ\nbody\nbody\nbody\nchanged\n'
mk empty.t 'Alpha\nbody\nbody\nbody\nbody\n' 'Alpha\nbody\nbody\nbody\nchanged\n'
mk bin.n 'a\000b\nbody\n' 'a\000c\nbody\n'
mk b.p 'sub foo {\n  1;\n  2;\n  3;\n  4;\n}\n' 'sub foo {\n  1;\n  2;\n  3;\n  four;\n}\n'
printf 'Mixed Case\nx\nx\nx\nx\n' > ./up.t; git add up.t; git commit -qm up -- up.t; printf 'Mixed Case\nx\nx\nx\nchanged\n' > up.t
# Run every configuration under both locales git can be started in.
for loc in C C.UTF-8; do
  export LC_ALL=$loc
  for opts in "-U0" "-U1" "-U1 -W" "-U1 --function-context"; do
    # shellcheck disable=SC2086
    check "$repo" diff $opts HEAD~ HEAD
  done
  check "$repo" log -p -U1 -1
  check "$repo" show -U1 HEAD
  check "$repo" format-patch --stdout -U1 -1
  check "$repo" diff -U1 -W --stat HEAD~ HEAD
  # Built-in drivers use the old path's attribute; a rename between drivers
  # takes the old driver's pattern, else the new one's.
  # Custom patterns.
  cfgs='
diff.cc.funcname=^Alpha.*
diff.cc.funcname=!^Alpha two\n^Alpha.*
diff.cc.funcname=^(Alpha) .*
diff.cc.funcname=^[A-Z][a-z]* one
diff.cc.xfuncname=^(Alpha|Beta) .*
diff.cc.xfuncname=^(A|Al|Alpha)
diff.cc.xfuncname=!^Alpha one$
diff.cc.xfuncname=^Be
diff.cc.xfuncname=^Alpha.*$
diff.cc.xfuncname=x*
diff.cc.xfuncname=^.*$
diff.cc.xfuncname=^[[:alpha:]]+
diff.cc.xfuncname=^[]A]+
diff.cc.xfuncname=^(Alpha|Beta)[ ]+(one|two)
diff.cc.xfuncname=^[^[:space:]]+[ ]{1,2}(one)
diff.cc.xfuncname=[
diff.cc.xfuncname=(
diff.cc.xfuncname=a{2,1}
diff.cc.funcname=!static
diff.cc.xfuncname=!static
diff.cc.funcname=\\(
diff.cc.funcname=\\(Alpha\\)
diff.cc.funcname=Alpha\\|Beta
diff.cc.funcname=Beta\\+
diff.cc.funcname=Alpha*
'
  printf '%s\n' "$cfgs" | while IFS= read -r c; do
    [ -n "$c" ] || continue
    printf '%s\n' "$c"
  done > "$out/cfgs"
  while IFS= read -r c; do
    c=$(printf '%b' "$c")  # \n in a line stands for a newline inside the value
    check "$cases" -c "$c" diff -U0 a.c
    check "$cases" -c "$c" diff -U1 -W a.c
    check "$cases" -c "$c" diff -U0 --stat a.c
  done < "$out/cfgs"
  check "$cases" -c diff.cc.funcname=^Alpha.* -c 'diff.cc.xfuncname=^Be.*' diff -U0 a.c
  check "$cases" -c 'diff.cc.xfuncname=^Be.*' -c diff.cc.funcname=^Alpha.* diff -U0 a.c
  check "$cases" -c 'diff.CC.funcname=^Alpha.*' diff -U0 a.c
  check "$cases" -c 'diff.cc.FuncName=^Alpha.*' diff -U0 a.c
  check "$cases" -c 'diff.Cpp.funcname=^int.*' diff -U0 a.x
  check "$cases" diff -U0 a.x a.y a.n a.s a.u
  check "$cases" -c 'diff.default.xfuncname=^int.*' diff -U0 a.n a.s
  check "$cases" -c 'diff.default.xfuncname=^int.*' diff -U0 a.x a.y
  check "$cases" -c 'diff.nosuch.xfuncname=^int.*' diff -U0 a.n
  check "$cases" -c 'diff.cpp.xfuncname=^body.*' diff -U0 a.y
  check "$cases" -c 'diff.cpp.funcname=^body.*' diff -U0 a.y
  # Trailing space, CRLF, UTF-8, truncation, empty match.
  for f in a.t crlf.t utf.t long.t empty.t up.t; do
    check "$cases" -c 'diff.custom.xfuncname=^([A-Z].*)$' diff -U0 "$f"
    check "$cases" -c 'diff.custom.xfuncname=^([A-Z].*)$' diff -U1 -W "$f"
    check "$cases" -c 'diff.custom.xfuncname=^[A-Z].*$' diff -U0 "$f"
    check "$cases" -c 'diff.custom.xfuncname=^Alpha( ?)' diff -U0 "$f"
    check "$cases" -c 'diff.custom.xfuncname=()' diff -U0 "$f"
    check "$cases" -c 'diff.custom.xfuncname=^[a-z]+' diff -U0 "$f"
    check "$cases" -c 'diff.custom.xfuncname=^(mixed case)' diff -U0 "$f"
    check "$cases" -c 'diff.custom.xfuncname=^.' diff -U0 "$f"
    check "$cases" -c 'diff.custom.xfuncname=^[^ ]+ (.*)$' diff -U0 "$f"
    check "$cases" -c 'diff.custom.xfuncname=.é.' diff -U0 "$f"
    check "$cases" -c 'diff.custom.xfuncname=[^a]+$' diff -U0 "$f"
  done
  check "$cases" -c 'diff.custom.xfuncname=^Mixed' -c diff.custom.xfuncname=^mixed diff -U0 up.t
  # diff.<driver>.binary.
  for v in true false auto TRUE Auto yes no 1 0; do
    check "$cases" -c "diff.cpp.binary=$v" diff a.y
    check "$cases" -c "diff.nosuch.binary=$v" diff a.n bin.n
    check "$cases" -c "diff.default.binary=$v" diff a.s bin.n
  done
  check "$cases" -c diff.nosuch.binary diff a.n bin.n
  check "$cases" -c diff.cpp.binary=maybe diff a.y
  check "$cases" diff bin.n
  check "$cases" diff -a bin.n
  check "$cases" diff --stat a.u a.s
  check "$cases" diff --numstat a.u a.s
  # Perl driver, case folding of IPATTERN drivers, driver names.
  check "$cases" diff -U1 b.p
  check "$cases" -c 'diff.perl.xfuncname=^sub .*' diff -U1 b.p
  # Rename between drivers, with and without content change; stash show.
  if [ ! -d "$out/rn" ]; then
    git init -q "$out/rn" && (
      cd "$out/rn" && printf '*.c diff=cc\n*.p diff=perl\n*.y diff=cpp\n' > .gitattributes &&
      printf 'Alpha 1\nsub x {\n1\n2\n3\n4\n5\n6\n7\n}\n' > r.c &&
      printf 'sub x {\n1\n2\n3\n4\n5\n6\n7\n}\n' > s.c && cp r.c u.y &&
      git add -A && git commit -qm one &&
      git mv r.c r.p && git mv s.c s.y && git mv u.y u.c &&
      sed -i 's/^5$/five/' r.p s.y u.c && git add -A && git commit -qm two &&
      sed -i 's/^2$/two/' r.p && git stash -q && git stash apply -q &&
      mkdir -p ni1 ni2 && cp r.p ni1/a.y && sed 's/^1$/one/' r.p > ni2/a.y
    ) || exit 1
  fi
  for opts in "-U1" "-U1 -W" "-U0 --word-diff"; do
    # shellcheck disable=SC2086
    check "$out/rn" -c 'diff.cc.xfuncname=^Alpha.*' -c 'diff.cpp.xfuncname=^sub.*' diff -M $opts HEAD~ HEAD
    check "$out/rn" -c 'diff.cc.xfuncname=^Alpha.*' diff -M $opts HEAD~ HEAD
    check "$out/rn" -C -c 'diff.cc.xfuncname=^Alpha.*' log -p $opts -1
    check "$out/rn" diff $opts
    check "$out/rn" diff --no-index $opts ni1/a.y ni2/a.y
    check "$out/rn" -c 'diff.cpp.xfuncname=^sub.*' diff --no-index $opts ni1/a.y ni2/a.y
  done
  check "$out/rn" stash show -p
  check "$out/rn" -c diff.context=1 -c diff.perl.xfuncname='^sub.*' stash show -p
  check "$out/rn" -c 'diff.perl.xfuncname=^sub.*' format-patch --stdout -U1 -1
  check "$out/rn" -c 'diff.cc.xfuncname=^Alpha.*' show -M -U1
  # Word diff per driver.
  for opts in "--word-diff" "--word-diff=porcelain" "--color-words" "--word-diff=plain -U0"; do
    # shellcheck disable=SC2086
    check "$repo" diff $opts HEAD~ HEAD
  done
  check "$repo" -c diff.wordRegex='[a-z]+' diff --word-diff HEAD~ HEAD
  check "$repo" -c diff.cpp.wordRegex='[a-z]+' diff --word-diff HEAD~ HEAD
  check "$repo" -c diff.nosuch.wordRegex='[a-z]+' diff --word-diff HEAD~ HEAD
  check "$repo" diff --word-diff-regex='[a-z_]+' HEAD~ HEAD
  check "$repo" -c diff.cpp.wordRegex='[a-' diff --word-diff HEAD~ HEAD
  # A driver that fails partway: git has printed the files before it, whether
  # the patches are computed in this process or shared with workers.
  for mode in 0 force; do
    export NGIT_DIFF_PARALLEL=$mode
    check "$repo" -c diff.cpp.xfuncname='[a-' diff HEAD~ HEAD
    check "$repo" -c diff.cpp.xfuncname='[a-' diff --word-diff HEAD~ HEAD
    check "$repo" -c diff.cpp.wordRegex='[a-' diff --word-diff HEAD~ HEAD
    check "$repo" -c diff.cpp.xfuncname='[a-' log -p
    check "$repo" -c diff.cpp.xfuncname='[a-' format-patch --stdout -1
    check "$repo" -c diff.cpp.xfuncname='[a-' format-patch --stdout --no-stat -1
    check "$repo" -c diff.cpp.xfuncname='[a-' show --stat -p
    check "$repo" -c diff.cpp.textconv=false log -p --word-diff
    check "$repo" -c diff.cpp.xfuncname='[a-' log --graph -p --color
    unset NGIT_DIFF_PARALLEL
  done
  check "$cases" -c 'diff.custom.wordRegex=[a-z]+' diff --word-diff a.t
  check "$cases" -c 'diff.custom.wordRegex=[a-z]+|[0-9]+' diff --word-diff=porcelain a.t
  check "$cases" -c 'diff.cc.wordRegex=\\w+' diff --word-diff a.c
  # Added and deleted files under binary, -diff and a driver; a long C# record
  # that made a backtracking matcher exponential; word diff of Japanese text.
  extra="$out/extra"; rm -rf "$extra"; mkdir -p "$extra" && (
    cd "$extra" && git init -q . && printf 'seed\n' > seed.txt && git add seed.txt &&
    git -c user.name=t -c user.email=t@t commit -qm seed &&
    printf '*.bin binary\n*.nd -diff\n*.cs diff=csharp\n*.t diff=cpp\n*.jp diff=default\n' > .gitattributes &&
    git add .gitattributes && git -c user.name=t -c user.email=t@t commit -qm attrs &&
    printf 'one\ntwo\n' > old.bin && printf 'one\ntwo\n' > old.nd && git add old.bin old.nd &&
    git -c user.name=t -c user.email=t@t commit -qm old &&
    git rm -q old.bin old.nd && printf 'x\ny\n' > new.bin && printf 'x\ny\n' > new.nd &&
    printf 'void M() {\n}\n' > new.cs && git add new.bin new.nd new.cs ) >/dev/null 2>&1
  check "$extra" diff --cached
  check "$extra" diff --cached --stat
  check "$extra" diff --cached -W
  (cd "$extra" && git -c user.name=t -c user.email=t@t commit -qm add) >/dev/null 2>&1
  long=$(awk 'BEGIN { for (i = 0; i < 40; i++) printf "a<b> c"; }')
  printf 'class K {\n  %s;\n  int one;\n  int two;\n  int three;\n  int four;\n  int five;\n  int six;\n  int seven;\n  int eight;\n}\n' "$long" > "$extra/k.cs"
  (cd "$extra" && git add k.cs && git -c user.name=t -c user.email=t@t commit -qm k &&
   sed 's/seven/SEVEN/' k.cs > k2 && mv k2 k.cs) >/dev/null 2>&1
  [ "$(ulimit -t)" = unlimited ] && ulimit -t 120
  check "$extra" diff -U1 k.cs
  printf 'こんにちは世界 テキスト abc\n' > "$extra/a.jp"; (cd "$extra" && git add a.jp && git -c user.name=t -c user.email=t@t commit -qm jp) >/dev/null 2>&1
  printf 'こんばんは世界 テキスト abd\n' > "$extra/a.jp"
  check "$extra" diff --word-diff
  check "$extra" diff --word-diff-regex='[^[:space:]]+'
  check "$extra" diff --color-words
  # Word and line anchors inside a REG_NEWLINE pattern, back references.
  printf 'foo_bar foobar e1x end\nalpha beta\n' > "$extra/anchor.txt"
  (cd "$extra" && git add anchor.txt && git -c user.name=t -c user.email=t@t commit -qm anchor) >/dev/null 2>&1
  printf 'foo_baz foobat e2x End\nalpha  bete\n' > "$extra/anchor.txt"
  for rx in '\bfoo[a-z]*' '\<[a-z]+\>|.' '(^|x)[a-z]+' '[a-z]+$|[0-9]' 'a$b|^f|\Bo' '(a)\1|[a-z]'; do
    check "$extra" diff --word-diff-regex="$rx" anchor.txt
  done
  (cd "$extra" && git checkout -q anchor.txt)
  # Colors: a heading that starts with blanks, CRLF and empty context lines.
  printf '    ### Head\r\n\r\n\none two\r\nthree\r\nfour\r\nfive\n\n\r\n' > "$extra/crlf.c3"
  (cd "$extra" && printf '*.c3 diff=lead\n' >> .gitattributes && git add crlf.c3 .gitattributes &&
   git -c user.name=t -c user.email=t@t commit -qm crlf && sed 's/five/5 five/' crlf.c3 > k3 && mv k3 crlf.c3) >/dev/null 2>&1
  for opt in --color --color-words '--color --word-diff' '--color --word-diff=porcelain'; do
    check "$extra" -c 'diff.lead.xfuncname=^ +###.*' diff $opt crlf.c3
    check "$extra" -c 'diff.lead.xfuncname=^ +###.*' diff $opt -U1 crlf.c3
  done
  # A driver string without a value, from the command line and from a file.
  check "$extra" -c diff.lead.funcname diff crlf.c3
  printf '[diff "lead"]\n\twordRegex\n' > "$extra/novalue"
  check "$extra" -c include.path="$extra/novalue" diff --word-diff crlf.c3
  # Undecodable bytes before the changed word must not shift the word bounds.
  for bad in '\377' 'caf\303' '\355\240\200'; do
    printf "$bad abc def\n" > "$extra/bad.txt"
    (cd "$extra" && git add bad.txt && git -c user.name=t -c user.email=t@t commit -qm bad) >/dev/null 2>&1
    printf "$bad abc xyz\n" > "$extra/bad.txt"
    check "$extra" diff --word-diff-regex='[a-z]+' --word-diff
    check "$extra" diff --word-diff-regex='[^[:space:]]+' --color-words
  done
done
echo "diff-userdiff: $pass passed, $fail failed"
[ "$fail" = 0 ]
