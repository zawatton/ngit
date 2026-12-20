#!/bin/sh
# Check the charset conversions of ngit-charset.el against the C library's iconv.
# NGIT_CHARSET_RANDOM sets how many random texts per charset; NGIT_CHARSET_FULL=1
# tries every code.
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d "$TMPDIR/am-charsets.XXXXXX") || exit 2
trap 'rm -rf "$out"' 0
python3 "$root/test/charset-check.py" "${NGIT_CHARSET_RANDOM:-60}" "${NGIT_CHARSET_SEED:-1}" ${NGIT_CHARSET_FULL:+full} >"$out/cases" || { echo "FAIL generator"; exit 1; }
NGIT_TEST_LISP="$root/lisp" NGIT_TEST_CASES="$out/cases" \
    "${NGIT_NELISP:?set NGIT_NELISP}" --batch -Q -l "$root/test/charset-check.el" >"$out/log" 2>&1 || { cat "$out/log"; exit 1; }
cat "$out/log"
grep -q '^charset: [1-9][0-9]* passed, 0 failed$' "$out/log"
