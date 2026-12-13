#!/bin/sh
# Compare top-level Git option parsing and early exits with Git.
# Usage: TMPDIR=/outside/repository sh test/global-options.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d) || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$HOME" "$XDG_CONFIG_HOME" "$out/repo" "$out/empty" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit"
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo "global-options: $out is inside a repository; set TMPDIR elsewhere"
  exit 1
fi
git init -q -b main "$out/repo" || exit 1
printf 'one\n' >"$out/repo/file"
git -C "$out/repo" add file && git -C "$out/repo" commit -qm initial || exit 1
printf 'untracked\n' >"$out/repo/loose"

pass=0 fail=0
check() {
  label=$1; shift
  git "$@" >"$out/go" 2>"$out/ge"; gr=$?
  "$ngit" "$@" >"$out/no" 2>"$out/ne"; nr=$?
  if [ "$gr" = "$nr" ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL $label: $* (rc $gr/$nr)"
    diff "$out/go" "$out/no" | head -8
    diff "$out/ge" "$out/ne" | head -8
  fi
}
check_shape() {
  label=$1; kind=$2; shift 2
  git "$@" >"$out/go" 2>"$out/ge"; gr=$?
  "$ngit" "$@" >"$out/no" 2>"$out/ne"; nr=$?
  case $kind in
    path)
      valid=yes
      for file in "$out/go" "$out/no"; do
        if [ "$(wc -l <"$file")" -ne 1 ] || ! grep -Eq '^/.+$' "$file"; then valid=; fi
      done
      ;;
    build)
      valid=yes
      if ! grep -Eq '^git version [0-9]+\.[0-9]+\.[0-9]+$' "$out/go" ||
         ! grep -Eq '^git version [0-9]+\.[0-9]+\.[0-9]+$' "$out/no" ||
         [ "$(sed -n '1p' "$out/go")" != "$(sed -n '1p' "$out/no")" ]; then valid=; fi
      for file in "$out/go" "$out/no"; do
        [ "$(grep -Ec '^cpu: [^[:space:]]+$' "$file")" -eq 1 ] || valid=
        [ "$(grep -Ec '^no commit associated with this build$|^built from commit: [0-9a-f]{7,40}$' "$file")" -eq 1 ] || valid=
        [ "$(grep -Ec '^sizeof-long: [0-9]+$' "$file")" -eq 1 ] || valid=
        [ "$(grep -Ec '^sizeof-size_t: [0-9]+$' "$file")" -eq 1 ] || valid=
        [ "$(grep -Ec '^shell-path: /.+$' "$file")" -eq 1 ] || valid=
        if ! awk 'NR == 1 && $0 ~ /^git version [0-9]+\.[0-9]+\.[0-9]+$/ { next } $0 ~ /^[[:alnum:]_-]+: .+$/ { next } $0 == "no commit associated with this build" { next } $0 ~ /^built from commit: [0-9a-f]+$/ { next } { exit 1 }' "$file"; then valid=; fi
      done
      ;;
  esac
  if [ "$nr" -eq 0 ] && [ "$gr" -eq 0 ] && [ -n "$valid" ] && [ ! -s "$out/ne" ] && [ ! -s "$out/ge" ]; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL $label: output shape or exit status (rc $gr/$nr)"
    cat "$out/no" "$out/ne"
  fi
}

# Version spellings and precedence. --build-options is checked by shape because
# its values describe the local build; installation path options are likewise
# required to return one absolute path and success.
check 'version short' -v
check 'version long' --version
check 'version before terminator' --version -- status
check 'version clustered short' -vv
check 'version after -C' -C "$out" --version
check 'version with config' -c core.quotePath=false --version
check 'version with pager flags' --no-pager --version
check 'version subcommand' version
check 'version subcommand help' version -h
check 'version subcommand clustered help first' version -hv
check 'version subcommand clustered unknown before help' version -vh
check 'version subcommand unknown option' version --unknown
check 'version subcommand unknown option and usage stream' version --build-optionsjunk
check 'version subcommand assignment on help' version --help=x
check 'version build-options value rejected' version --build-options=1
check 'version subcommand negative build options' version --no-build-options
check 'version subcommand negative value rejected' version --no-build-options=1
check_shape 'version subcommand abbreviated build options' build version --build
check_shape 'version subcommand short build abbreviation' build version --b
check_shape 'version subcommand ignores operands while parsing' build version ignored --build-options
check 'version subcommand abbreviated negative option' version --no-b
check 'version subcommand ambiguous negative option' version --no-
check 'version subcommand help all' version --help-all
check 'version subcommand parser help after operand' version ignored --help
check 'version subcommand end-of-options' version --end-of-options --unknown
check 'version subcommand bad end-of-options assignment' version --end-of-options=1
check 'version subcommand missing toggle assignment' version --=1
check 'version subcommand negative toggle assignment' version --no-=1
check 'version subcommand did-you-mean' version -bui
check 'version subcommand mistyped no-option' version -no-foo
check 'version subcommand no assignment' version --no=1
check_shape 'version build metadata' build --version --build-options
check_shape 'exec path' path --exec-path
check_shape 'HTML path' path --html-path
check_shape 'man path' path --man-path
check_shape 'info path' path --info-path

# Malformed or unknown top-level options use Git's exact stdout, stderr, and
# status contract. Full --help is deliberately out of scope
# because it opens documentation through the host's pager/browser.
check 'unknown option' --ngit-global-options-unknown
check 'unknown option with command' --ngit-global-options-unknown status
check 'removed super-prefix option' --super-prefix=x --version
check 'removed super-prefix separate value' --super-prefix x --version
check 'missing -C value' -C
check 'missing -c value' -c
check 'missing config-env value' --config-env
check 'missing config-env assignment' --config-env=core.x
check 'missing git-dir value' --git-dir
check 'missing work-tree value' --work-tree
check 'missing namespace value' --namespace
check 'unknown option after version' --version --unknown
check 'unknown command after terminator' -- definitely-not-a-git-option
check 'option-shaped positional after terminator' -- --version
check 'option after positional command' version -- --build-options

# Every global option in Git 2.47.3's top-level usage, exercised with cheap
# commands. Cases also cover ordering, repeated options, and pathspec modes.
check 'C path' -C "$out/repo" status --short
check 'repeated C paths' -C "$out" -C repo status --short
check 'C path is a file' -C "$out/repo/file" --version
check 'C missing path' -C "$out/does-not-exist" status
check 'C after config' -c core.quotePath=false -C "$out/repo" status --short
check 'config before command' -c core.quotepath=false -C "$out/repo" status --short
check 'config order last wins' -c core.quotepath=true -c core.quotepath=false -C "$out/repo" status --short
export NGIT_GLOBAL_CONFIG_VALUE=false
check 'config-env supplied variable' --config-env=core.quotepath=NGIT_GLOBAL_CONFIG_VALUE -C "$out/repo" status --short
check 'config-env absent variable' --config-env=core.quotepath=NGIT_GLOBAL_CONFIG_ABSENT --version
check 'config changes status output' -c status.showUntrackedFiles=no -C "$out/repo" status --short
export NGIT_GLOBAL_STATUS_VALUE=no
check 'config-env changes status output' --config-env=status.showUntrackedFiles=NGIT_GLOBAL_STATUS_VALUE -C "$out/repo" status --short
check 'attribute source equals form' --attr-source=HEAD -C "$out/repo" status --short
check 'attribute source separate form' --attr-source HEAD -C "$out/repo" status --short
check 'exec-path with command' --exec-path="$out" -C "$out/repo" status --short
check 'exec-path set and displayed' --exec-path="$out/override" --exec-path
check 'empty command listing selector' --list-cmds=
check 'nohelpers command listing selector' --list-cmds=nohelpers
check 'unknown command listing selector' --list-cmds=ngit-test-unknown
check 'paginate' --paginate --version
check 'short pager' -p --version
check 'no pager' --no-pager --version
check 'short no pager' -P --version
check 'no replace objects' --no-replace-objects -C "$out/repo" status --short
check 'no lazy fetch' --no-lazy-fetch -C "$out/repo" status --short
check 'no optional locks' --no-optional-locks -C "$out/repo" status --short
check 'no advice' --no-advice -C "$out/repo" status --short
check 'option environment propagation' -C "$out/repo" -c 'alias.option-env=!printf "%s\n" "$GIT_EXEC_PATH" "$GIT_PAGER" "$GIT_NAMESPACE" "$GIT_ADVICE" "$GIT_NO_LAZY_FETCH" "$GIT_NO_REPLACE_OBJECTS" "$GIT_OPTIONAL_LOCKS"' --exec-path=. -P --namespace foo --no-advice --no-lazy-fetch --no-replace-objects --no-optional-locks option-env
check 'bare' --bare --version
check 'git-dir equals form' --git-dir="$out/repo/.git" status --short
check 'git-dir separate form' --git-dir "$out/repo/.git" status --short
check 'work-tree equals form' --git-dir="$out/repo/.git" --work-tree="$out/repo" status --short
check 'work-tree separate form' --git-dir "$out/repo/.git" --work-tree "$out/repo" status --short
check 'namespace equals form' --git-dir="$out/repo/.git" --namespace=probe status --short
check 'namespace separate form' --git-dir "$out/repo/.git" --namespace probe status --short
check 'bare with git-dir' --bare --git-dir="$out/repo/.git" status --short
check 'config-env equals form' --config-env=core.quotepath=NGIT_GLOBAL_CONFIG_VALUE -C "$out/repo" status --short
check 'literal pathspecs' --literal-pathspecs -C "$out/repo" ls-files -- 'f*'
check 'no literal pathspecs' --no-literal-pathspecs -C "$out/repo" ls-files -- 'file'
check 'literal pathspec flags last wins' --literal-pathspecs --no-literal-pathspecs -C "$out/repo" ls-files -- 'f*'
check 'glob pathspecs' --glob-pathspecs -C "$out/repo" ls-files -- 'f*'
check 'no glob pathspecs' --noglob-pathspecs -C "$out/repo" ls-files -- 'f*'
check 'icase pathspecs' --icase-pathspecs -C "$out/repo" ls-files -- 'FILE'
check 'mixed pathspec flags' --no-literal-pathspecs --glob-pathspecs --icase-pathspecs -C "$out/repo" ls-files -- 'F*'
check 'unknown option after version is diagnosed' --version --git-dir
check 'version ignores positional command' --version status
check 'version diagnoses option after positional command' --version status --unknown
check_shape 'exec-path before command' path --exec-path status
check 'no pager after -C' -C "$out/repo" --no-pager status --short
check 'config after -C' -C "$out/repo" -c core.quotepath=false status --short
check 'global options before and after command' -C "$out/repo" status --no-optional-locks --short
check 'global-looking option after command is command option' -C "$out/repo" status --no-renames --short

echo "global-options: $pass passed, $fail failed"
[ "$fail" -eq 0 ]
