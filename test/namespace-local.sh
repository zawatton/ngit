#!/bin/sh
set -eu
ngit=${1:?usage: namespace-local.sh NGIT}
ngit=$(cd "$(dirname "$ngit")" && pwd)/$(basename "$ngit")
cd "$(mktemp -d)" || exit 1
root=$PWD
export HOME=$root/home GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1 LC_ALL=C
mkdir "$HOME" "$root/git" "$root/ngit"
cd "$root/git" || exit 1
git init -q
oid=$(printf x | git hash-object -w --stdin)
git update-ref refs/namespaces/ns/refs/test/inside "$oid"
git update-ref refs/test/plain "$oid"
git pack-refs --all --prune
cp -a . "$root/ngit/"
for mode in option option-separate environment ordinary environment-ordinary; do
  set +e
  cd "$root/git" || exit 1
  case $mode in
    option) git --namespace=ns ls-remote . >"$root/git.out" 2>"$root/git.err"; gs=$? ;;
    option-separate) git --namespace ns ls-remote . >"$root/git.out" 2>"$root/git.err"; gs=$? ;;
    environment) GIT_NAMESPACE=ns git ls-remote . >"$root/git.out" 2>"$root/git.err"; gs=$? ;;
    ordinary) git show-ref >"$root/git.out" 2>"$root/git.err"; gs=$? ;;
    environment-ordinary) GIT_NAMESPACE=ns git show-ref >"$root/git.out" 2>"$root/git.err"; gs=$? ;;
  esac
  cd "$root/ngit" || exit 1
  case $mode in
    option) "$ngit" --namespace=ns ls-remote . >"$root/ngit.out" 2>"$root/ngit.err"; ns=$? ;;
    option-separate) "$ngit" --namespace ns ls-remote . >"$root/ngit.out" 2>"$root/ngit.err"; ns=$? ;;
    environment) GIT_NAMESPACE=ns "$ngit" ls-remote . >"$root/ngit.out" 2>"$root/ngit.err"; ns=$? ;;
    ordinary) "$ngit" show-ref >"$root/ngit.out" 2>"$root/ngit.err"; ns=$? ;;
    environment-ordinary) GIT_NAMESPACE=ns "$ngit" show-ref >"$root/ngit.out" 2>"$root/ngit.err"; ns=$? ;;
  esac
  set -e
  if [ "$gs" -ne "$ns" ] || ! cmp -s "$root/git.out" "$root/ngit.out" || ! cmp -s "$root/git.err" "$root/ngit.err"; then
    printf 'FAIL namespace %s (git=%s ngit=%s)\n' "$mode" "$gs" "$ns" >&2
    diff -u "$root/git.out" "$root/ngit.out" >&2 || :
    diff -u "$root/git.err" "$root/ngit.err" >&2 || :
    exit 1
  fi
done
printf 'PASS namespace local transport and ordinary ref listing: 5 cases\n'
