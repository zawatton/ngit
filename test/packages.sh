#!/bin/sh
# Usage: packages.sh PROGRAM...
# Run the ERT tests of packages/* with PROGRAM (NeLisp or Emacs), each package
# alone on the load path, so that a use of ngit's own modules fails.
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P)
bad=0
for d in "$root"/packages/*/; do
  name=$(basename "$d")
  out=$("$@" -Q --batch ${NELISP_COMPAT:+-L "$NELISP_COMPAT"} -L "$d/src" -l "$d/test/$name-test.el" \
    -f ert-run-tests-batch-and-exit 2>&1)
  rc=$?
  ran=$(printf '%s\n' "$out" | sed -n 's/^Ran \([1-9][0-9]*\) tests.*/\1/p')
  if [ $rc -eq 0 ] && [ -n "$ran" ]; then echo "PASS $name $ran"; else
    bad=1; echo "FAIL $name rc=$rc"; printf '%s\n' "$out" | tail -n 15
  fi
done
exit $bad
