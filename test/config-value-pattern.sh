#!/bin/sh
set -eu
ngit=${1:?usage: config-value-pattern.sh NGIT}
ngit=$(cd "$(dirname "$ngit")" && pwd)/$(basename "$ngit")
cd "$(mktemp -d)" || exit 1
root=$PWD
export HOME=$root/home GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
mkdir "$HOME" "$root/repo"
cd "$root/repo" || exit 1
git init -q
git config --add demo.value alpha
git config --add demo.value beta
git config --add demo.empty ''
git config http.proxy generic
git config http.https://example.com/a.proxy path-a
git config demo.color 'bold red'
git config demo.normal normal
git config demo.colorbool always
git config demo.nocolor never
git config demo.autocolor auto
git config demo.badbool 'red bold'
git config demo.number 1k
git config demo.path '~/config-path'
git config demo.relative 'relative/path'
git config demo.badpath '~ngit-user-that-does-not-exist/file'
git config demo.expiry '2024-01-01 00:00:00 +0000'
git config demo.never never
git config demo.badexpiry nonsense
cp -a . "$root/ngit-repo"
cd "$root/ngit-repo" || exit 1
for args in '--get demo.value alpha' '--get demo.value beta' '--get demo.value z' '--get demo.value a.*' '--get-all demo.value a.*' '--get demo.empty ^$' '--fixed-value --get demo.value alpha' '--fixed-value --get demo.value a.*' '--fixed-value --get-all demo.value alpha' '--default fallback --get demo.missing' '--default=fallback --get demo.missing' '--default fallback --get demo.value' '--default fallback --get-all demo.missing' '--type=color --default=#bad --get demo.missing' '--bool --get demo.colorbool' '--type=bool --get demo.nocolor' '--bool --get demo.badbool' '--bool --default yes --get demo.missing' '--bool --default bad --get demo.missing' '--int --get demo.number' '--type=int --get demo.number' '--int --get demo.value' '--bool-or-int --get demo.number' '--type=bool-or-int --get demo.colorbool' '--bool-or-str --get demo.number' '--type=bool-or-str --get demo.badbool' '--path --get demo.path' '--type=path --get demo.relative' '--path --get demo.badpath' '--expiry-date --get demo.expiry' '--type=expiry-date --get demo.never' '--expiry-date --get demo.badexpiry' '--type=color --get demo.color' '--type=color --get demo.normal' '--type=wat --get demo.missing' 'get --url https://example.com/a/b http.proxy' 'get --url https://example.com/abc http.proxy' 'set --comment hello demo.comment value' '--comment=#note --add demo.comment two' 'set --value=beta demo.value changed' '--replace-all demo.value gamma alpha' '--fixed-value --replace-all demo.value literal a.*' '--get-regexp demo.value' '--get-regexp demo.value alpha' '--get-regexp demo.value z' '--fixed-value --get-regexp demo.value alpha' '--bool --get-regexp demo' '--get-regexp [' '--get-regexp' '--name-only --get-regexp demo' '--name-only --get demo.value' '-z --get demo.value' '-z --get-all demo.value alpha' '-z --get-regexp demo.value' '-z --name-only --get-regexp demo' '-z --list' '-z --name-only --list' '--get-urlmatch http.proxy https://example.com/a/b' '--get-urlmatch http.proxy https://example.com/abc' '--get-urlmatch http.missing https://example.com/a' '--get-urlmatch http.proxy nope' '--get-urlmatch' '--fixed-value --get-urlmatch http.proxy https://example.com/' '--get-color demo.color' '--get-color demo.normal' '--get-color demo.missing' '--get-color demo.missing blue' '--get-color demo.empty' '--get-colorbool demo.colorbool' '--get-colorbool demo.colorbool true' '--get-colorbool demo.nocolor true' '--get-colorbool demo.autocolor' '--get-colorbool demo.missing' '--get-colorbool demo.missing true' '--get-colorbool demo.badbool true' '--get-colorbool' '--show-scope --get demo.value' '--show-scope --show-origin --get demo.value' '--show-scope --file .git/config --get demo.value' '--show-scope --list' '--show-scope --show-origin --list' '--show-names --get demo.value' '--show-names --get-all demo.value alpha'; do
  set +e
  cd "$root/repo" || exit 1
  git config $args >"$root/git.out" 2>"$root/git.err"; gs=$?
  cd "$root/ngit-repo" || exit 1
  "$ngit" config $args >"$root/ngit.out" 2>"$root/ngit.err"; ns=$?
  set -e
  if [ "$gs" -ne "$ns" ] || ! cmp -s "$root/git.out" "$root/ngit.out" || ! cmp -s "$root/git.err" "$root/ngit.err"; then
    printf 'FAIL %s (git=%s ngit=%s)\n' "$args" "$gs" "$ns" >&2
    diff -u "$root/git.out" "$root/ngit.out" >&2 || :
    diff -u "$root/git.err" "$root/ngit.err" >&2 || :
    exit 1
  fi
  case $args in
    *--comment*)
      if ! cmp -s "$root/repo/.git/config" "$root/ngit-repo/.git/config"; then
        printf 'FAIL config file after %s\n' "$args" >&2
        diff -u "$root/repo/.git/config" "$root/ngit-repo/.git/config" >&2 || :
        exit 1
      fi
      ;;
  esac
done
for args in '--unset demo.value ^alpha$' '--unset-all demo.value ^beta$' '--fixed-value --unset-all demo.value a.*'; do
  set +e
  cd "$root/repo" || exit 1
  git config $args >"$root/git.out" 2>"$root/git.err"; gs=$?
  cd "$root/ngit-repo" || exit 1
  "$ngit" config $args >"$root/ngit.out" 2>"$root/ngit.err"; ns=$?
  set -e
  if [ "$gs" -ne "$ns" ] || ! cmp -s "$root/git.out" "$root/ngit.out" || ! cmp -s "$root/git.err" "$root/ngit.err" || ! cmp -s "$root/repo/.git/config" "$root/ngit-repo/.git/config"; then
    printf 'FAIL config mutation %s (git=%s ngit=%s)\n' "$args" "$gs" "$ns" >&2
    diff -u "$root/repo/.git/config" "$root/ngit-repo/.git/config" >&2 || :
    exit 1
  fi
done
for args in '--rename-section demo demo2' '--remove-section demo2' '--rename-section http transport' '--remove-section missing'; do
  set +e
  cd "$root/repo" || exit 1
  git config $args >"$root/git.out" 2>"$root/git.err"; gs=$?
  cd "$root/ngit-repo" || exit 1
  "$ngit" config $args >"$root/ngit.out" 2>"$root/ngit.err"; ns=$?
  set -e
  if [ "$gs" -ne "$ns" ] || ! cmp -s "$root/git.out" "$root/ngit.out" || ! cmp -s "$root/git.err" "$root/ngit.err" || ! cmp -s "$root/repo/.git/config" "$root/ngit-repo/.git/config"; then
    printf 'FAIL config section edit %s (git=%s ngit=%s)\n' "$args" "$gs" "$ns" >&2
    diff -u "$root/repo/.git/config" "$root/ngit-repo/.git/config" >&2 || :
    exit 1
  fi
done
for editor in : false; do
  export GIT_EDITOR=$editor
  set +e
  cd "$root/repo" || exit 1
  git config --edit >"$root/git.out" 2>"$root/git.err"; gs=$?
  cd "$root/ngit-repo" || exit 1
  "$ngit" config --edit >"$root/ngit.out" 2>"$root/ngit.err"; ns=$?
  set -e
  if [ "$gs" -ne "$ns" ] || ! cmp -s "$root/git.out" "$root/ngit.out" || ! cmp -s "$root/git.err" "$root/ngit.err" || ! cmp -s "$root/repo/.git/config" "$root/ngit-repo/.git/config" || [ -e "$root/ngit-repo/.git/config.lock" ]; then
    printf 'FAIL config edit with %s (git=%s ngit=%s)\n' "$editor" "$gs" "$ns" >&2
    diff -u "$root/git.err" "$root/ngit.err" >&2 || :
    exit 1
  fi
done
cat >"$root/editor.sh" <<'EOF'
#!/bin/sh
printf '\n[edited]\n\tvalue = yes\n' >>"$1"
EOF
chmod +x "$root/editor.sh"
export GIT_EDITOR="$root/editor.sh"
set +e
cd "$root/repo" || exit 1
git config --edit >"$root/git.out" 2>"$root/git.err"; gs=$?
cd "$root/ngit-repo" || exit 1
"$ngit" config --edit >"$root/ngit.out" 2>"$root/ngit.err"; ns=$?
set -e
if [ "$gs" -ne "$ns" ] || ! cmp -s "$root/git.out" "$root/ngit.out" || ! cmp -s "$root/git.err" "$root/ngit.err" || ! cmp -s "$root/repo/.git/config" "$root/ngit-repo/.git/config" || [ -e "$root/ngit-repo/.git/config.lock" ]; then
  printf 'FAIL config edit with modifying editor (git=%s ngit=%s)\n' "$gs" "$ns" >&2
  diff -u "$root/repo/.git/config" "$root/ngit-repo/.git/config" >&2 || :
  exit 1
fi
unset GIT_EDITOR
printf '[demo]\nvalue = first\nvalue = second\n' >"$root/stdin.conf"
set +e
cd "$root/repo" || exit 1
git config --file - --list <"$root/stdin.conf" >"$root/git.out" 2>"$root/git.err"; gs=$?
cd "$root/ngit-repo" || exit 1
"$ngit" config --file - --list <"$root/stdin.conf" >"$root/ngit.out" 2>"$root/ngit.err"; ns=$?
set -e
if [ "$gs" -ne "$ns" ] || ! cmp -s "$root/git.out" "$root/ngit.out" || ! cmp -s "$root/git.err" "$root/ngit.err"; then
  printf 'FAIL config --file - (git=%s ngit=%s)\n' "$gs" "$ns" >&2
  diff -u "$root/git.out" "$root/ngit.out" >&2 || :
  diff -u "$root/git.err" "$root/ngit.err" >&2 || :
  exit 1
fi
cmp "$root/repo/.git/config" "$root/ngit-repo/.git/config"
printf 'PASS config value patterns, writes, section edits, editor, stdin files, typed values, regexp, URL/color, scope, names, and NUL output: 91 cases\n'
