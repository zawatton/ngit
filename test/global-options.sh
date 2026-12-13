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

# Isolated discovery fixtures: aliases and external helpers must not depend
# on the user's config or installed Git command set.
mkdir -p "$out/exec" "$out/path" "$out/repo/sub/deep" || exit 1
mkdir -p "$out/exec-target/child" "$out/exec-target/exec" || exit 1
ln -s "$out/exec-target/child" "$out/exec-link" || exit 1
git init -q --bare "$out/bare.git" || exit 1
git -C "$out/repo" config core.bare false || exit 1
git config --file "$GIT_CONFIG_GLOBAL" alias.ngit-list-global '!echo alias-first' || exit 1
git config --file "$GIT_CONFIG_GLOBAL" alias.ngit-list-second version || exit 1
git config --file "$GIT_CONFIG_GLOBAL" alias.ngit-alias-exec '!git-ngit-exec-probe' || exit 1
git config --file "$GIT_CONFIG_GLOBAL" alias.ngit-path-order '!case "$PATH" in "$NGIT_TEST_EXEC_PREFIX":*) echo exec-path-first;; *) echo other-first;; esac' || exit 1
git config --file "$GIT_CONFIG_GLOBAL" completion.commands 'ngit-config-one +ngit-config-two -status' || exit 1
export NGIT_TEST_EXEC_PREFIX="$out/exec"
cat >"$out/exec/git-ngit-exec-probe" <<'EOF'
#!/bin/sh
printf 'exec-helper\n'
EOF
cat >"$out/path/git-ngit-path-probe" <<'EOF'
#!/bin/sh
printf 'path-helper\n'
EOF
cat >"$out/path/git-ngit-list-global" <<'EOF'
#!/bin/sh
printf 'competing-helper\n'
EOF
cat >"$out/path/git-ngit-exec-probe" <<'EOF'
#!/bin/sh
printf 'path-helper\n'
EOF
cat >"$out/path/git-ngit--path-probe" <<'EOF'
#!/bin/sh
printf 'path-dash-helper\n'
EOF
cat >"$out/exec/git-status" <<'EOF'
#!/bin/sh
printf 'wrong external status\n'
EOF
cat >"$out/exec-target/exec/git-ngit-exec-probe" <<'EOF'
#!/bin/sh
printf 'raw-dotdot-helper\n'
EOF
chmod +x "$out/exec/git-ngit-exec-probe" "$out/path/git-ngit-path-probe" "$out/path/git-ngit-list-global" "$out/path/git-ngit-exec-probe" "$out/path/git-ngit--path-probe" || exit 1
chmod +x "$out/exec/git-status" || exit 1
chmod +x "$out/exec-target/exec/git-ngit-exec-probe" || exit 1
cat >"$out/repo/.git/hooks/pre-commit" <<'EOF'
#!/bin/sh
case "$PATH" in
  "$NGIT_TEST_EXEC_PREFIX":*) exit 0 ;;
  *) exit 77 ;;
esac
EOF
chmod +x "$out/repo/.git/hooks/pre-commit" || exit 1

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
check 'option environment propagation' -C "$out/repo" -c 'alias.option-env=!printf "%s\n" "$GIT_EXEC_PATH" "$GIT_PAGER" "$GIT_ADVICE" "$GIT_NO_LAZY_FETCH" "$GIT_NO_REPLACE_OBJECTS" "$GIT_OPTIONAL_LOCKS"' --exec-path=. -P --no-advice --no-lazy-fetch --no-replace-objects --no-optional-locks option-env
check 'bare' --bare --version
check 'git-dir equals form' --git-dir="$out/repo/.git" status --short
check 'git-dir separate form' --git-dir "$out/repo/.git" status --short
check 'work-tree equals form' --git-dir="$out/repo/.git" --work-tree="$out/repo" status --short
check 'work-tree separate form' --git-dir "$out/repo/.git" --work-tree "$out/repo" status --short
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

# --bare selects repository setup behavior; check bare and non-bare locations,
# explicit paths, and option order against Git.
check 'bare query from bare cwd' -C "$out/bare.git" --bare rev-parse --is-bare-repository
check 'bare query inside work tree' -C "$out/bare.git" --bare rev-parse --is-inside-work-tree
check 'bare query inside git dir' -C "$out/bare.git" --bare rev-parse --is-inside-git-dir
check 'bare query show top level' -C "$out/bare.git" --bare rev-parse --show-toplevel
check 'bare query honors core.bare true' --git-dir="$out/bare.git" rev-parse --is-bare-repository
check 'non-bare query honors core.bare false' --git-dir="$out/repo/.git" rev-parse --is-bare-repository
check 'bare query from ordinary repo' --bare -C "$out/repo" rev-parse --is-bare-repository
check 'ordinary repo then bare query' -C "$out/repo" --bare rev-parse --is-bare-repository
check 'bare status from ordinary repo' --bare -C "$out/repo" status --short
# Under a UTF-8 locale, Lisp `error' would curve the quotes (format-message);
# git prints the path between plain apostrophes.
LC_ALL=C.UTF-8 git -C "$out/repo" --bare rev-parse --is-bare-repository >/dev/null 2>"$out/ge"
LC_ALL=C.UTF-8 "$ngit" -C "$out/repo" --bare rev-parse --is-bare-repository >/dev/null 2>"$out/ne"
if cmp -s "$out/ge" "$out/ne"; then pass=$((pass + 1))
else fail=$((fail + 1)); echo "FAIL bare not-a-repo quotes under UTF-8"; diff "$out/ge" "$out/ne" | head -4; fi
check 'bare with explicit bare git-dir' --bare --git-dir="$out/bare.git" rev-parse --is-bare-repository
check 'bare with explicit non-bare git-dir' --bare --git-dir="$out/repo/.git" rev-parse --is-bare-repository
check 'explicit git-dir then bare' --git-dir="$out/repo/.git" --bare rev-parse --is-bare-repository
check 'work-tree then bare' --work-tree="$out/repo" --git-dir="$out/repo/.git" --bare status --short
check 'bare then work-tree' --bare --work-tree="$out/repo" --git-dir="$out/repo/.git" status --short
mv "$out/bare.git/config" "$out/bare.git/config.saved" || exit 1
check 'bare query seeds missing core.bare config' -C "$out/bare.git" --bare rev-parse --is-bare-repository

# -C accepts literal values, repeated directory changes, and path types that
# fail during setup. FIFO and symlink fixtures are kept under the test TMPDIR.
check 'C literal parent traversal' -C "$out/repo/sub/deep/../.." status --short
check 'C parent traversal to valid repo' -C "$out/repo/sub/.." status --short
check 'C missing component before parent traversal' -C "$out/missing/../repo" status --short
check 'C repeated parent traversal' -C "$out/repo/sub" -C .. status --short
check 'C empty path' -C '' --version
check 'C empty path with command' -C '' status --short
mkfifo "$out/cwd-fifo" || exit 1
check 'C FIFO path' -C "$out/cwd-fifo" --version
ln -s "$out/repo" "$out/repo-link" || exit 1
check 'C symlink path' -C "$out/repo-link" status --short
check 'C symlink with relative follow-up' -C "$out" -C repo-link status --short

# Exec-path controls both the displayed path and external Git helpers. PATH
# remains a separate lookup route for shell aliases and helper discovery.
check 'exec-path external command' --exec-path="$out/exec" ngit-exec-probe
check 'exec-path external command after C' -C "$out/repo" --exec-path="$out/exec" ngit-exec-probe
check 'exec-path external command relative' --exec-path=./exec ngit-exec-probe
GIT_EXEC_PATH="$out/exec" check 'environment exec-path external command' ngit-exec-probe
GIT_EXEC_PATH="$out/exec" PATH="$out/path:$PATH" check 'environment exec-path precedes PATH helper' ngit-exec-probe
GIT_EXEC_PATH="$out/exec" check 'environment exec-path query' --exec-path
GIT_EXEC_PATH=./exec check 'relative environment exec-path query' --exec-path
GIT_EXEC_PATH=./exec check 'relative environment exec-path helper' ngit-exec-probe
GIT_EXEC_PATH="$out/exec-link/../exec" check 'exec-path preserves symlink parent traversal' ngit-exec-probe
GIT_EXEC_PATH=../../../exec check 'relative environment exec-path after C' -C "$out/repo/sub/deep" ngit-exec-probe
GIT_EXEC_PATH=../../../exec PATH="$out/path:$PATH" check 'relative environment exec-path shell alias after C' -C "$out/repo/sub/deep" ngit-alias-exec
GIT_EXEC_PATH= check_shape 'empty environment exec-path query' path --exec-path
GIT_EXEC_PATH="$out/exec" check 'empty explicit exec-path query' --exec-path= --exec-path
GIT_EXEC_PATH="$out/path" check 'explicit exec-path overrides environment' --exec-path="$out/exec" ngit-exec-probe
GIT_EXEC_PATH="$out/exec" PATH="$out/path:$PATH" check 'empty explicit exec-path leaves PATH helper visible' --exec-path= ngit-exec-probe
GIT_EXEC_PATH="$out/exec" PATH="$out/path:$PATH" check 'empty explicit exec-path does not prepend exec path' --exec-path= ngit-path-order
GIT_EXEC_PATH="$out/exec" PATH="$out/path:$PATH" check 'environment exec-path shell alias' ngit-alias-exec
GIT_EXEC_PATH="$out/exec" PATH="$out/path:$PATH" check 'environment exec-path prefixes alias PATH' ngit-path-order
GIT_EXEC_PATH="$out/exec" check 'builtin wins over external helper' -C "$out/repo" status --short
GIT_EXEC_PATH="$out/exec" check 'environment exec-path after C' -C "$out/repo" ngit-exec-probe
GIT_EXEC_PATH="$out/exec" check 'hook sees environment exec path in PATH' -C "$out/repo" commit --allow-empty --quiet -m hook-path
PATH="$out/path:$PATH" check 'shell alias invokes helper under exec-path override' --exec-path="$out/exec" ngit-alias-exec
PATH="$out/path:$PATH" check 'shell alias sees explicit exec-path first' --exec-path="$out/exec" ngit-path-order

# Git's category selectors other than main are compared exactly. Main is
# intentionally project-specific for ngit, whose command set differs from the
# installed Git build; the dedicated assertion checks stable ngit commands.
check 'list aliases from isolated global config' --list-cmds=alias
check 'list config commands' --list-cmds=config
check 'list config with plus and minus tokens' -c completion.commands='ngit-config-one +ngit-config-two -ngit-config-one' --list-cmds=config
check 'list others from isolated exec path' --exec-path="$out/exec" --list-cmds=others
PATH="$out/path:$PATH" check 'list others helper filtered' --exec-path="$out/exec" --list-cmds=others,nohelpers
check 'list nohelpers only' --list-cmds=nohelpers
check 'list builtins category' --list-cmds=builtins
check 'list parseopt category' --list-cmds=parseopt
check 'list mainporcelain category' --list-cmds=list-mainporcelain
check 'list guide category' --list-cmds=list-guide
check 'list info category' --list-cmds=list-info
check 'list alias and config order' --list-cmds=alias,config
check 'list config and alias order' --list-cmds=config,alias
check 'list repeated aliases' --list-cmds=alias,alias
check 'list trailing empty category' --list-cmds=alias,
check 'list category with nohelpers filter' --list-cmds=alias,nohelpers
check 'list nohelpers before aliases' --list-cmds=nohelpers,alias
check 'list builtin with nohelpers' --list-cmds=builtins,nohelpers
check 'list unknown list category' --list-cmds=list-foo
check 'list unknown list category after valid category' --list-cmds=alias,list-foo
check 'list leading empty category' --list-cmds=,alias
check 'list interior empty category' --list-cmds=alias,,config

check_main_project() {
  sed -n '/^(defconst ngit--commands$/,/^(defun /p' "$root/lisp/ngit-cli.el" |
    awk 'match($0, /"[^"]+"/) { print substr($0, RSTART + 1, RLENGTH - 2) }' |
    LC_ALL=C sort >"$out/main-expected"
  "$ngit" --list-cmds=main >"$out/no" 2>"$out/ne"; nr=$?
  if [ "$nr" -eq 0 ] && [ ! -s "$out/ne" ] && [ -s "$out/main-expected" ] &&
     cmp -s "$out/main-expected" "$out/no"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo 'FAIL project main command listing: output differs from the ngit dispatch table'
    cat "$out/no" "$out/ne"
  fi
}
check_main_project
check_main_with_aliases() {
  selector=$1
  "$ngit" --list-cmds="$selector" >"$out/no" 2>"$out/ne"; nr=$?
  case $selector in
    main,alias) { cat "$out/main-expected"; git --list-cmds=alias; } >"$out/main-alias-expected" ;;
    alias,main) { git --list-cmds=alias; cat "$out/main-expected"; } >"$out/main-alias-expected" ;;
  esac
  if [ "$nr" -eq 0 ] && [ ! -s "$out/ne" ] && cmp -s "$out/main-alias-expected" "$out/no"; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1)); echo "FAIL project command listing $selector: output differs from ngit commands plus configured aliases"
    cat "$out/no" "$out/ne"
  fi
}
check_main_with_aliases main,alias
check_main_with_aliases alias,main
check 'list alias command-line override' -c alias.ngit-list-global=version --list-cmds=alias
check 'alias command-line override behavior' -c alias.ngit-list-global=version ngit-list-global --version

# setup_explicit_git_dir: GIT_DIR must name a repository (is_git_directory).
GIT_DIR="$out/missing-gitdir" check 'missing GIT_DIR status' status --short
GIT_DIR="$out/missing-gitdir" check 'missing GIT_DIR rev-parse' rev-parse --is-inside-work-tree
GIT_DIR="$out/empty" check 'non-repository GIT_DIR' rev-parse --git-dir
# Without --exec-path or GIT_EXEC_PATH, ngit must not export its own bin
# directory: a real git run from a hook would look for its helpers there.
git init -q "$out/hookrepo" || exit 1
cat >"$out/hookrepo/.git/hooks/pre-commit" <<'HOOK'
#!/bin/sh
printf '%s|%s\n' "${GIT_EXEC_PATH-unset}" "${PATH%%:*}" >"$HOOK_ENV_OUT"
HOOK
chmod +x "$out/hookrepo/.git/hooks/pre-commit"
expected="unset|${PATH%%:*}"
(unset GIT_EXEC_PATH; HOOK_ENV_OUT="$out/hook-env.out" "$ngit" -C "$out/hookrepo" commit -q --allow-empty -m hook >/dev/null 2>&1)
if [ "$(cat "$out/hook-env.out" 2>/dev/null)" = "$expected" ]; then pass=$((pass + 1))
else fail=$((fail + 1)); echo "FAIL plain hook environment: $(cat "$out/hook-env.out" 2>/dev/null) (want $expected)"; fi
echo "global-options: $pass passed, $fail failed"
[ "$fail" -eq 0 ]
