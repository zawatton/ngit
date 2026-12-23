#!/bin/sh
# A thread that ends while the supervisor lists its children is not an error;
# a missing file of a living process still is.
set -eu
ulimit -v 8388608
root=$(cd "$(dirname "$0")/.." && pwd)
cat <<'EOF' | sed "s|@ROOT@|$root|" >"${TMPDIR:-/tmp}/ngit-guard-proc.$$.el"
(push "@ROOT@/lisp" load-path)
(require 'ngit-transport-guard)
(let ((self (emacs-pid)))
  ;; Thread 1 belongs to init, never to this process.
  (message "ended thread: %S" (ngit-guard--proc self "task/1/children"))
  (message "ended process: %S" (ngit-guard--proc 999999999 "stat"))
  (message "living: %S" (and (ngit-guard--proc self "stat") t))
  (message "missing file: %S"
           (condition-case nil (ngit-guard--proc self "no-such-file")
             (file-error 'error))))
EOF
trap 'rm -f "${TMPDIR:-/tmp}/ngit-guard-proc.$$.el"' EXIT
actual=$("${NGIT_NELISP:-nelisp}" --batch --load "${TMPDIR:-/tmp}/ngit-guard-proc.$$.el" 2>&1) || true
expected='ended thread: nil
ended process: nil
living: t
missing file: error'
if [ "$actual" = "$expected" ]; then
  echo "transport-guard-proc: 4 passed, 0 failed"
else
  printf 'FAIL transport-guard-proc\n%s\n' "$actual"
  exit 1
fi
