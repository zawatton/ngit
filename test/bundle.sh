#!/bin/sh
# Release smoke test. The inner test uses only POSIX tools and coreutils.
set -eu
ulimit -v 8388608

exercise() (
    mkdir "$2"
    cd "$2"
    ngit_cmd=$1
    "$ngit_cmd" -c init.defaultBranch=main init --template= .
    "$ngit_cmd" config user.name Test
    "$ngit_cmd" config user.email test@example.org
    "$ngit_cmd" config core.abbrev 7
    "$ngit_cmd" config core.autocrlf false
    "$ngit_cmd" config commit.gpgSign false
    "$ngit_cmd" config gc.auto 0
    mkdir -p .git/hooks
    cat >.git/hooks/pre-commit <<'HOOK'
#!/bin/sh
[ -z "${LD_LIBRARY_PATH+x}${NGIT_NELISP+x}${NGIT_NELISP_ROOT+x}" ]
HOOK
    chmod +x .git/hooks/pre-commit
    export GIT_AUTHOR_DATE='2001-02-03T04:05:06+0000'
    export GIT_COMMITTER_DATE=$GIT_AUTHOR_DATE
    printf 'base\n' >file
    "$ngit_cmd" add file
    "$ngit_cmd" commit -m initial
    "$ngit_cmd" branch side
    "$ngit_cmd" switch -q side
    printf 'side\n' >other
    "$ngit_cmd" add other
    "$ngit_cmd" commit -m side
    "$ngit_cmd" switch -q main
    "$ngit_cmd" merge --ff-only side
    "$ngit_cmd" branch
    printf 'modified\n' >>file
    "$ngit_cmd" status --short
    "$ngit_cmd" diff
    "$ngit_cmd" stash push
    "$ngit_cmd" stash list
    "$ngit_cmd" gc --quiet
    "$ngit_cmd" fsck
    "$ngit_cmd" log --oneline -20
    "$ngit_cmd" show-ref
    "$ngit_cmd" ls-files --stage
    "$ngit_cmd" rev-list --objects --all
)

# Minimal systems have neither diff nor cmp.
same() {
    if command -v diff >/dev/null; then diff -u "$1" "$2"; return; fi
    [ "$(cat "$1")" = "$(cat "$2")" ] || { echo "$1 and $2 differ" >&2; return 1; }
}

# Commands in this PATH cannot find Git, Emacs, Python or a compiler.
without_git() (
    ngit_path=$1
    ngit_cmd=$2
    ngit_repo=$3
    mkdir "$ngit_path"
    for ngit_tool in sh chmod mkdir stat find cat head env flock mv rm readlink; do
        if ngit_file=$(command -v "$ngit_tool"); then ln -s "$ngit_file" "$ngit_path/$ngit_tool"; fi
    done
    export PATH=$ngit_path
    if command -v git; then exit 1; fi
    exercise "$ngit_cmd" "$ngit_repo"
)

if [ "${1:-}" = --smoke ]; then
    shift
    ngit_bundle=$1
    ngit_test=$2
    ngit_runner=$ngit_bundle/bin/ngit
    mkdir -p "$ngit_test" "$HOME"
    trap 'ngit_rc=$?; if [ "$ngit_rc" -ne 0 ]; then
        for ngit_log in "$ngit_test/"*.err; do
            if [ -f "$ngit_log" ]; then cat "$ngit_log" >&2; fi
        done
    fi' EXIT
    if command -v git >/dev/null && [ "$(git --version)" = 'git version 2.47.3' ]; then
        # Use the same pathname for each init message and repo comparison.
        exercise git "$ngit_test/repo" >"$ngit_test/git.out" 2>"$ngit_test/git.err"
        mv "$ngit_test/repo" "$ngit_test/git-repo"
    fi
    exercise "$ngit_runner" "$ngit_test/repo" >"$ngit_test/ngit.out" 2>"$ngit_test/ngit.err"
    if [ -f "$ngit_test/git.out" ]; then
        same "$ngit_test/git.out" "$ngit_test/ngit.out"
        same "$ngit_test/git.err" "$ngit_test/ngit.err"
        git -C "$ngit_test/repo" fsck --strict
        git -C "$ngit_test/repo" diff-files --quiet
    else
        [ ! -s "$ngit_test/ngit.err" ] || { cat "$ngit_test/ngit.err" >&2; exit 1; }
    fi
    mv "$ngit_test/repo" "$ngit_test/normal"
    (
        export NGIT_TEST_MISSING_LIBZ=1 NGIT_TEST_MISSING_GNUTLS=1
        without_git "$ngit_test/path" "$ngit_runner" "$ngit_test/repo"
    ) >"$ngit_test/fallback.out" 2>"$ngit_test/fallback.err"
    same "$ngit_test/ngit.out" "$ngit_test/fallback.out"
    same "$ngit_test/ngit.err" "$ngit_test/fallback.err"
    if NGIT_TEST_MISSING_GNUTLS=1 "$ngit_runner" ls-remote https://127.0.0.1:1/repo \
        >"$ngit_test/tls.out" 2>"$ngit_test/tls.err"; then
        echo 'HTTPS unexpectedly succeeded without GnuTLS' >&2
        exit 1
    fi
    grep -F 'HTTPS requires libgnutls.so.30' "$ngit_test/tls.err"
    exit 0
fi

ngit_root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P)
ngit_work=$(mktemp -d "${TMPDIR:-/tmp}/ngit-bundle.XXXXXXXX")
# Keep the logs on a failing run.
trap 'ngit_rc=$?; if [ "$ngit_rc" -eq 0 ]; then chmod -R u+w "$ngit_work"; rm -rf -- "$ngit_work"; else echo "Bundle test logs: $ngit_work" >&2; fi' EXIT
"$ngit_root/tools/build-bundle.sh" "$ngit_work/a"
"$ngit_root/tools/build-bundle.sh" "$ngit_work/b"
set -- "$ngit_work/a/"*.tar.gz
ngit_archive=$1
cmp "$ngit_archive" "$ngit_work/b/${ngit_archive##*/}"
(cd "$ngit_work/a" && sha256sum -c -- ./*.sha256)
mkdir "$ngit_work/extracted 空" "$ngit_work/home"
tar -xzf "$ngit_archive" -C "$ngit_work/extracted 空"
ngit_bundle=$ngit_work/extracted\ 空/${ngit_archive##*/}
ngit_bundle=${ngit_bundle%.tar.gz}
(cd "$ngit_bundle" && sha256sum --quiet -c MANIFEST)
printf '%s\n' "$ngit_work" >"$ngit_bundle/lisp/bundle-path-probe.elc"
if python3 "$ngit_root/tools/check-bundle-paths.py" "$ngit_bundle" "$ngit_work"; then
    echo 'build-machine paths passed the bundle audit' >&2
    exit 1
fi
rm -- "$ngit_bundle/lisp/bundle-path-probe.elc"

ngit_home=$ngit_work/home
ngit_clean() { env -i PATH=/usr/bin:/bin HOME="$ngit_home" "$@"; }
ngit_clean sh "$ngit_root/test/bundle.sh" --smoke "$ngit_bundle" "$ngit_work/smoke"
ngit_repo=$ngit_work/smoke/normal
ngit_image=$(find "$ngit_home/.cache/ngit" -type f -name ngit.cold)
[ -n "$ngit_image" ]
ngit_check_image() {
    ngit_clean "$ngit_bundle/runtime/nelisp" --cold-load-from "$1" --eval "$2"
}
ngit_check_image "$ngit_image" '(kill-emacs (if (and ngit-main--image-elc
    (zerop (hash-table-count ngit-native--library-handles))
    (zerop (hash-table-count nl-ffi--libraries))
    (byte-code-function-p (symbol-function (quote nl-ffi--dlsym)))) 0 1))'
ngit_check_image "$ngit_image" '(progn
    (require (quote ngit-transport-http))
    (setq ngit-native--skip-zlib t)
    (unless (and (eq (ngit-http--gzip-backend) (quote raw))
                 (ngit-transport-kernel-prepare))
      (kill-emacs 1))
    (let ((input (ngit-http--file)))
      (ngit-http--call "fputc" 120 input)
      (let* ((encoded (car (ngit-http--gzip input 1)))
             (decoded (ngit-http--gunzip encoded)))
        (kill-emacs (if (and (= (ngit-http--call "fgetc" decoded) 120)
                             (= (logand (ngit-http--call "fgetc" decoded) #xffffffff) #xffffffff))
                        0 1)))))'

# Preserve source size and mtime; the digest and ctime still detect the edit.
ngit_edited=$ngit_bundle/lisp/ngit-version.el
cp -p -- "$ngit_edited" "$ngit_work/version"
sed -i 's/Git release string/Git Release string/' "$ngit_edited"
touch -r "$ngit_work/version" "$ngit_edited"
ngit_clean "$ngit_bundle/bin/ngit" -C "$ngit_repo" rev-parse HEAD >"$ngit_work/head"
ngit_check_image "$ngit_image" '(kill-emacs (if ngit-main--image-elc 1 0))'
cp -p -- "$ngit_work/version" "$ngit_edited"
ngit_edited=$ngit_bundle/packages/nl-ffi/src/nl-ffi.el
cp -p -- "$ngit_edited" "$ngit_work/ffi"
printf '\n(defvar ngit-test-bundle-edited-ffi t)\n' >>"$ngit_edited"
ngit_clean "$ngit_bundle/bin/ngit" -C "$ngit_repo" rev-parse HEAD >/dev/null
ngit_check_image "$ngit_image" '(kill-emacs (if (boundp (quote ngit-test-bundle-edited-ffi)) 0 1))'
cp -p -- "$ngit_work/ffi" "$ngit_edited"

mkdir "$ngit_work/moved" "$ngit_work/link"
mv -- "$ngit_bundle" "$ngit_work/moved/bundle é"
ngit_bundle=$ngit_work/moved/bundle\ é
chmod -R a-w "$ngit_bundle"
ln -s -- "$ngit_bundle/bin/ngit" "$ngit_work/link/ngit"
env -i PATH="$ngit_work/link:/usr/bin:/bin" HOME="$ngit_home" XDG_CACHE_HOME="$ngit_work/xdg" \
    ngit -C "$ngit_repo" rev-parse HEAD >"$ngit_work/moved-head"
cmp "$ngit_work/head" "$ngit_work/moved-head"
[ -n "$(find "$ngit_work/xdg" -type f -name ngit.cold)" ]

if command -v podman >/dev/null; then
    if podman info >"$ngit_work/podman.log" 2>&1; then
        for ngit_image in debian:13-slim debian:12 fedora archlinux; do
            if podman image exists "$ngit_image"; then
                podman run --rm --pull=never --network none \
                    -v "$ngit_bundle:/bundle:ro" -v "$ngit_root/test/bundle.sh:/smoke.sh:ro" \
                    --entrypoint /usr/bin/env "$ngit_image" -i HOME=/tmp/home PATH=/usr/bin:/bin \
                    sh /smoke.sh --smoke /bundle /tmp/smoke
            else
                printf 'Skipped Podman image %s (unavailable locally)\n' "$ngit_image"
            fi
        done
    else
        printf 'Skipped Podman smoke tests: %s\n' "$(head -n 1 "$ngit_work/podman.log")"
    fi
else
    echo 'Skipped Podman smoke tests (Podman unavailable)'
fi
echo 'Bundle smoke tests passed'
