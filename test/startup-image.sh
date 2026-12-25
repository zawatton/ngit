#!/bin/sh
# Exercise startup in a private copy with a replaceable runtime.
set -eu
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
tmp=$(mktemp -d "${TMPDIR:-/tmp}/ngit-image.XXXXXXXX")
trap 'rm -rf "$tmp"' EXIT
runtime=$(readlink -f "$(command -v "${NGIT_NELISP:-nelisp}")")
ffi=$(CDPATH= cd -- "${NGIT_NELISP_ROOT:-$root/../nelisp}" && pwd)
mkdir "$tmp/tree" "$tmp/build-home" "$tmp/run-home" "$tmp/repo"
cp -R "$root/bin" "$root/tools" "$root/lisp" "$tmp/tree/"
# Record an actual image entry, independent of cache file creation.
sed -i '/^  (syscall-direct 3 9 0 0 0 0 0)/a\  (when (getenv "NGIT_TEST_IMAGE_MARK") (write-region "" nil (getenv "NGIT_TEST_IMAGE_MARK") nil (quote silent)))' "$tmp/tree/lisp/ngit-main.el"
if [ -f "$tmp/tree/lisp/.elc-stamp" ]; then
  touch "$tmp/tree/lisp/.elc-stamp"
fi
mkdir "$tmp/runtime"
for file in "$runtime" "$runtime".cold "$runtime".cold.digest; do
  if [ -f "$file" ]; then cp "$file" "$tmp/runtime/"; fi
done
export NGIT_NELISP=$tmp/runtime/${runtime##*/} NGIT_NELISP_ROOT=$ffi
unset NGIT_NO_IMAGE NGIT_NO_ELC NGIT_PROFILE NGIT_MEMORY_BUDGET_MIB
export GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null LC_ALL=C
export NGIT_IMAGE_LOG=$tmp/build-log
ngit=$tmp/tree/bin/ngit
image=$tmp/tree/target/startup-image/ngit.cold
git -C "$tmp/repo" init -q --template=
printf 'x\n' >"$tmp/repo/file"
git -C "$tmp/repo" add file
git -C "$tmp/repo" -c user.name=Test -c user.email=test@example.test commit -qm initial

# Two first starts share the cache, each in an unrelated environment.
(HOME=$tmp/build-home TZ=Asia/Tokyo TERM=dumb; export HOME TZ TERM
 umask 077
 cd "$tmp/build-home"
 "$ngit" -C "$tmp/repo" rev-parse HEAD >"$tmp/first") &
first=$!
(HOME=$tmp/run-home TZ=UTC TERM=xterm; export HOME TZ TERM
 umask 022
 cd "$tmp/run-home"
 "$ngit" -C "$tmp/repo" rev-parse HEAD >"$tmp/second")
wait "$first"
cmp "$tmp/first" "$tmp/second"
test -s "$image"
built_inode=$(stat -c %i "$image")
# The warm-up succeeded, left nothing on disk and no state in the image.
if grep -q 'uncaught error' "$tmp/build-log"; then cat "$tmp/build-log"; exit 1; fi
grep -q '^Warm Up$' "$tmp/build-log"
test ! -e "${image%/*}/pending.d"
"$NGIT_NELISP" --cold-load-from "$image" --eval '
  (let ((bad nil))
    (dolist (name (quote (ngit-native--sha1-context ngit-native--sha1-functions
                          ngit--config-startup-repo ngit--config-startup-entries
                          ngit--rv-repo ngit--rv-commits ngit-wt--top)))
      (when (and (boundp name) (symbol-value name)) (push name bad)))
    (dolist (name (quote (ngit--loose-names ngit--commit-table ngit-wt--top-fds)))
      (when (and (boundp name) (hash-table-p (symbol-value name))
                 (> (hash-table-count (symbol-value name)) 0))
        (push name bad)))
    (dotimes (i (length ngit-native--buffers))
      (when (aref ngit-native--buffers i) (push i bad)))
    (when bad (princ (format "state left in the image: %S\n" bad)))
    (kill-emacs (if bad 1 0)))'
"$NGIT_NELISP" --cold-load-from "$image" --eval '
  (kill-emacs (if (and (zerop (hash-table-count nl-ffi--libraries))
                      (zerop (hash-table-count nl-ffi--dlsym-cache))
                      (zerop (hash-table-count ngit-native--fds))
                      (zerop (hash-table-count ngit-native--direct))
                      (not ngit-native--umask)
                      (not ngit-transport-kernel--address)
                      (not ngit-transport-kernel--attempted))
                 0 1))'

# Use a different cwd, config, timezone, locale, and umask.
cd "$tmp/repo"
export HOME=$tmp/run-home TZ=America/New_York TERM=xterm LC_ALL=C.UTF-8
unset GIT_CONFIG_GLOBAL
git config --global user.name 'Image runtime user'
git config --global user.email 'runtime@example.test'
snapshot() {
  "$ngit" config --get user.name
  "$ngit" log -1 --date=local --format='%h %ad'
  "$ngit" status --porcelain
  "$ngit" rev-parse --sq-quote '' '-q' '--batch' "@value" "$(printf 'raw\377\nbytes')"
}
export GIT_AUTHOR_DATE='1700000000 -0500'
NGIT_TEST_IMAGE_MARK=$tmp/entered-image snapshot >"$tmp/image-output"
test -f "$tmp/entered-image"
test "$built_inode" = "$(stat -c %i "$image")"
(NGIT_NO_IMAGE=1 NGIT_TEST_IMAGE_MARK=$tmp/disabled-image
 export NGIT_NO_IMAGE NGIT_TEST_IMAGE_MARK
 snapshot) >"$tmp/elc-output"
test ! -e "$tmp/disabled-image"
(NGIT_NO_ELC=1; export NGIT_NO_ELC; snapshot) >"$tmp/source-output"
cmp "$tmp/image-output" "$tmp/elc-output"
cmp "$tmp/image-output" "$tmp/source-output"
printf 'caller descriptor\n' >"$tmp/caller-fd"
NGIT_TEST_IMAGE_MARK=$tmp/blocked-image "$ngit" -c 'alias.readfd=!cat <&7' readfd \
  7<"$tmp/caller-fd" >"$tmp/actual-fd"
cmp "$tmp/caller-fd" "$tmp/actual-fd"
test ! -e "$tmp/blocked-image"
printf '#!/bin/sh\nexec "$NGIT_TEST_REAL_BINARY" "$@"\n' >"$tmp/runtime-wrapper"
chmod +x "$tmp/runtime-wrapper"
NGIT_TEST_REAL_BINARY=$NGIT_NELISP NGIT_NELISP=$tmp/runtime-wrapper \
  NGIT_TEST_IMAGE_MARK=$tmp/wrapper-image "$ngit" rev-parse HEAD >"$tmp/wrapped"
cmp "$tmp/first" "$tmp/wrapped"
test ! -e "$tmp/wrapper-image"
for mode in image source; do
  (umask 027
   if [ "$mode" = source ]; then export NGIT_NO_ELC=1; fi
   "$ngit" init -q --template= "$tmp/$mode")
done
test "$(stat -c %a "$tmp/image/.git/config")" = "$(stat -c %a "$tmp/source/.git/config")"

# Verify that a warm start uses the same file, and each input change replaces it.
inode() { stat -c %i "$image"; }
check_rebuild() {
  before=$(inode)
  "$@" >"$tmp/actual"
  cmp "$tmp/first" "$tmp/actual"
  test "$before" != "$(inode)"
}
before=$(inode)
"$ngit" rev-parse HEAD >"$tmp/actual"
cmp "$tmp/first" "$tmp/actual"
test "$before" = "$(inode)"
printf '\n;; Test source edit.\n' >>"$tmp/tree/lisp/ngit-log.el"
check_rebuild "$ngit" rev-parse HEAD
printf ';; Test file addition.\n' >"$tmp/tree/lisp/extra.el"
check_rebuild "$ngit" rev-parse HEAD
rm "$tmp/tree/lisp/extra.el"
check_rebuild "$ngit" rev-parse HEAD
ln -s "$ffi" "$tmp/other-root"
check_rebuild env NGIT_NELISP_ROOT="$tmp/other-root" "$ngit" rev-parse HEAD
check_rebuild "$ngit" rev-parse HEAD
cp "$runtime" "$NGIT_NELISP.new"
touch -t 200001010000 "$NGIT_NELISP.new"
mv "$NGIT_NELISP.new" "$NGIT_NELISP"
check_rebuild "$ngit" rev-parse HEAD
cp "$runtime" "$NGIT_NELISP.new"
touch -t 203701010000 "$NGIT_NELISP.new"
mv "$NGIT_NELISP.new" "$NGIT_NELISP"
check_rebuild "$ngit" rev-parse HEAD

# Incompatible executables must run their own fallback path.
for date in 200001010000 203701010000; do
  cp /bin/false "$NGIT_NELISP.new"
  touch -t "$date" "$NGIT_NELISP.new"
  mv "$NGIT_NELISP.new" "$NGIT_NELISP"
  if "$ngit" rev-parse HEAD >"$tmp/invalid"; then exit 1; fi
  test ! -s "$tmp/invalid"
done
cp "$runtime" "$NGIT_NELISP.new"
mv "$NGIT_NELISP.new" "$NGIT_NELISP"
check_rebuild "$ngit" rev-parse HEAD

chmod 644 "$image"
check_rebuild "$ngit" rev-parse HEAD
test "$(stat -c %a "$image")" = 600

# Build from a source-only installation.
find "$tmp/tree/lisp" -name '*.elc' -exec rm -f -- {} +
rm -f "$tmp/tree/lisp/.elc-stamp"
NGIT_TEST_IMAGE_MARK=$tmp/source-image check_rebuild "$ngit" rev-parse HEAD
test -f "$tmp/source-image"

# With a blocked tree cache, use a private XDG one, or run without a cache.
mv "$tmp/tree/target" "$tmp/first-target"
: >"$tmp/tree/target"
export XDG_CACHE_HOME=$tmp/cache
"$ngit" rev-parse HEAD >"$tmp/actual"
cmp "$tmp/first" "$tmp/actual"
test "$(stat -c %a "$XDG_CACHE_HOME/ngit")" = 700
test "$(find "$XDG_CACHE_HOME/ngit" -name ngit.cold | wc -l)" -eq 1
(unset XDG_CACHE_HOME HOME; "$ngit" rev-parse HEAD) >"$tmp/actual"
cmp "$tmp/first" "$tmp/actual"
# An output file limit forces a write failure without filling a filesystem.
(ulimit -f 64; XDG_CACHE_HOME=$tmp/write-failure "$ngit" rev-parse HEAD) >"$tmp/actual" 2>"$tmp/write-failure.stderr"
cmp "$tmp/first" "$tmp/actual"
# Exported variables with ordinary names reach hooks unchanged.
mkdir -p "$tmp/repo/.git/hooks"
printf '#!/bin/sh\necho "$n $a $here $version $cache $key $image $id $file $runtime"\n' >"$tmp/repo/.git/hooks/pre-commit"
chmod +x "$tmp/repo/.git/hooks/pre-commit"
out=$(cd "$tmp/repo" && n=1 a=2 here=3 version=4 cache=5 key=6 image=7 id=8 file=9 runtime=10 \
  sh -c 'export n a here version cache key image id file runtime; exec "$@"' sh \
  "$ngit" -c user.name=Test -c user.email=test@example.test commit --allow-empty -qm env 2>&1)
[ "$out" = "1 2 3 4 5 6 7 8 9 10" ] || { echo "FAIL exported variables: $out"; exit 1; }
rm "$tmp/repo/.git/hooks/pre-commit"
# A build that fails is not repeated for each command, and commands still work.
cp "$tmp/tree/tools/startup-image.el" "$tmp/builder"
printf '(unless (getenv "NGIT_IMAGE_WARM") (write-region "x" nil "%s/builds" t (quote silent)))\n(kill-emacs 3)\n' "$tmp" >"$tmp/tree/tools/startup-image.el"
for i in 1 2 3; do
  [ "$("$ngit" -C "$tmp/repo" rev-parse HEAD)" = "$(git -C "$tmp/repo" rev-parse HEAD)" ]
done
[ "$(cat "$tmp/builds")" = x ] || { echo "FAIL repeated failing builds"; exit 1; }
cp "$tmp/builder" "$tmp/tree/tools/startup-image.el"
NGIT_TEST_IMAGE_MARK=$tmp/recovered "$ngit" -C "$tmp/repo" rev-parse HEAD >/dev/null
[ -e "$tmp/recovered" ] || { echo "FAIL no image after the builder was repaired"; exit 1; }
git -C "$tmp/repo" rev-parse HEAD >"$tmp/first"
# A warm-up that fails, leaves state behind or loads a module gives a plain image.
for change in '(0 "init" "-q")/(1 "init" "-q")' \
  '(ngit-image--restore snapshot)/(progn (nconc ngit--commands (list 1)) (ngit-image--restore snapshot))' \
  '(ngit-image--restore snapshot)/(progn (fset (quote ngit-main) (quote ignore)) (ngit-image--restore snapshot))' \
  '"ngit-setup-cold" / '; do
  sed "s/${change%%/*}/${change#*/}/" "$tmp/builder" >"$tmp/tree/tools/startup-image.el"
  if cmp -s "$tmp/builder" "$tmp/tree/tools/startup-image.el"; then echo "FAIL no change: $change"; exit 1; fi
  : >"$tmp/build-log"
  rm -f "$tmp/recovered"
  NGIT_TEST_IMAGE_MARK=$tmp/recovered "$ngit" -C "$tmp/repo" rev-parse HEAD >"$tmp/actual"
  cmp "$tmp/first" "$tmp/actual"
  [ -e "$tmp/recovered" ] || { echo "FAIL no plain image after: $change"; exit 1; }
  grep -q 'Warm-up' "$tmp/build-log" || { cat "$tmp/build-log"; echo "FAIL warm-up accepted: $change"; exit 1; }
done
echo 'PASS startup image'
