#!/bin/sh
# format-patch mail headers must match git byte for byte: Subject joined
# from the first paragraph, wrapped at 78 columns or RFC 2047 encoded
# (non-ASCII, "=?"), From names quoted, wrapped or encoded, MIME headers
# for a non-ASCII message (not for a non-ASCII author alone), and patch
# file names cut to format.filenameMaxLength; and ngit am reading them
# back as git am does.
# Usage: sh test/format-patch-headers.sh
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null
export HOME="$out" XDG_CONFIG_HOME="$out/xdg"
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit"
git init -q -b main "$out/r" && cd "$out/r" || exit 1
echo 0 > f && git add f && git commit -qm base --author="Base <b@b>" || exit 1
i=0
mk() {
  i=$((i + 1)); echo $i >> f; git add f
  GIT_AUTHOR_NAME="$1" GIT_AUTHOR_EMAIL=a@example.com git commit -q -F "$out/msg" 2>/dev/null || exit 1
}
msg() { printf "$1" > "$out/msg"; }
msg 'short ascii\n'; mk "Plain Name"
msg 'ascii subject\n\nbody with \303\274n\303\257code\n'; mk Plain
msg 'ascii only\n'; mk "J\303\266hn D\305\223"
msg 'dots\n'; mk 'J. R. "Bob" \\ Doe'
msg 'a very long ascii subject line that certainly goes beyond seventy eight columns of text\n'; mk Plain
msg 'multi line\nsubject paragraph that continues  \n\nbody\n\n\n'; mk Plain
msg 'has =? marker\n'; mk Plain
msg '\346\227\245\346\234\254\350\252\236\343\201\256\344\273\266\345\220\215\343\201\214\343\201\250\343\201\246\343\202\202\351\225\267\343\201\217\343\201\252\343\202\213\345\240\264\345\220\210\343\201\253\343\201\251\343\201\256\343\202\210\343\201\206\343\201\253 mixed ascii_and=more\n'; mk Plain
msg 'averyveryveryveryveryveryveryveryveryveryveryveryveryveryveryverylongwordwithoutspaces here\n'; mk Plain
msg 'tab\there\n'; mk Plain
msg '\n\n  leading blank\n'; mk Plain
msg 'x\n'; mk "A Very Long Author Name That Goes On And On And On For Quite A While Indeed Yes"
msg 'x\n'; mk "\303\234n\303\257c\303\266d\303\251 Long Author Name That Goes On And On And On For Quite A While"
msg 'invalid \377 byte (git re-encodes it), a cut \303x sequence and a much longer tail to make the encoded words wrap\n'; mk Plain
msg 'y\n'; mk "$(printf 'J\303\266hn Q. (Dev) D\305\223 1+1=2_ok!')"
pass=0 fail=0
check() {
  # shellcheck disable=SC2068
  git $@ > "$out/g" 2>&1; gs=$?
  # shellcheck disable=SC2068
  "$ngit" $@ > "$out/n" 2>&1; ns=$?
  if [ $gs = $ns ] && cmp -s "$out/g" "$out/n"; then pass=$((pass + 1))
  else fail=$((fail + 1)); echo "FAIL ($gs/$ns): $*"; diff "$out/g" "$out/n" | head -8; fi
}
check format-patch --stdout -$i
check format-patch --stdout --color -$i
check format-patch --stdout -1
for cfg in "" "-c format.filenameMaxLength=20"; do
  rm -rf "$out/pg" "$out/pn"
  # shellcheck disable=SC2086
  git $cfg format-patch -q -o "$out/pg" -$i
  # shellcheck disable=SC2086
  "$ngit" $cfg format-patch -o "$out/pn" -$i >/dev/null
  if diff -r "$out/pg" "$out/pn" >/dev/null; then pass=$((pass + 1))
  else fail=$((fail + 1)); echo "FAIL: -o $cfg"; diff -r "$out/pg" "$out/pn" | head -6; fi
done
# ngit's own mails must survive ngit am as they survive git am: folded,
# encoded and quoted headers decoded, the subject cleaned, a long name
# replaced by the address (mailinfo's get_sane_name).
"$ngit" format-patch --stdout -$i > "$out/mbox"
git checkout -q -b viagit HEAD~$i && git am -q "$out/mbox" || exit 1
git log --format='%an <%ae> %ad%n%B' main~$i..HEAD > "$out/ref"
git checkout -q -b viangit main~$i && "$ngit" am "$out/mbox" >/dev/null 2>&1
git log --format='%an <%ae> %ad%n%B' main~$i..HEAD > "$out/got"
if cmp -s "$out/ref" "$out/got"; then pass=$((pass + 1))
else fail=$((fail + 1)); echo "FAIL: am round trip"; diff "$out/ref" "$out/got" | head -8; fi
echo "format-patch-headers: $pass passed, $fail failed"
[ $fail = 0 ]
