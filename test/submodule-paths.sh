#!/bin/sh
# Compare pathspecs that touch a submodule with Git.  Only literal text may
# name a submodule with a slash; a wildcard sees the name alone.
set -eu
ulimit -v 8388608
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
sh "$root/tools/build-elc.sh"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
export GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null GIT_AUTHOR_NAME=Test \
    GIT_AUTHOR_EMAIL=test@example.org GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.org
git init -q -b main "$work/repo"
cd "$work/repo"
mkdir s
echo x >s/x
git add .
git commit -qm base
git update-index --add --cacheinfo "160000,$(git rev-parse HEAD),s/module"
mkdir s/module
git commit -qm link
git update-index --cacheinfo "160000,$(git rev-parse HEAD),s/module"
set -f
passed=0 failed=0
while read -r path; do
    while read -r command; do
        # Both lists split into words on purpose.
        expected=$(git $command $path 2>&1 || echo "status $?")
        actual=$("$root/bin/ngit" $command $path 2>&1 || echo "status $?")
        if [ "$expected" = "$actual" ]; then
            passed=$((passed + 1))
        else
            failed=$((failed + 1))
            printf 'FAIL %s %s\n  git  %s\n  ngit %s\n' "$command" "$path" "$expected" "$actual"
        fi
    done <<'COMMANDS'
log --format=%s --
rev-list --count HEAD --
diff --name-only HEAD~1 HEAD --
diff --name-only --cached --
diff --name-only --cached HEAD~1 --
status --short --
ls-files --
ls-files -s --
grep -c x HEAD --
COMMANDS
done <<'PATHS'
s/module
s/module/
s/module/*
s/module/a
s/mod*
s/mod*/
s/module*
s/*/
s/x/
s/x/*
s/module/ s/x
:(glob)s/module/**
:(glob)s/**
:(glob)s/mod*/
:(icase)S/MODULE/
:(icase)S/MODULE/*
:(literal)s/module/
:!s/module/
:!s/module/*
:!s/mod*/
PATHS
echo "submodule-paths: $passed passed, $failed failed"
[ "$failed" -eq 0 ]
