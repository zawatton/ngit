#!/bin/sh
# Compare ref-filter formatting and rev-list display with Git byte for byte.
# Usage: TMPDIR=/outside/repository sh test/ref-format.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d "$TMPDIR/ref-format.XXXXXX") || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
mkdir -p "$out/repo" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
export GIT_AUTHOR_DATE="1700000000 +0000" GIT_COMMITTER_DATE="1700000000 +0000"
ngit="$root/bin/ngit" repo="$out/repo"
cd "$out" || exit 1
if git rev-parse --git-dir >/dev/null 2>&1 || "$ngit" rev-parse --show-toplevel >/dev/null 2>&1; then
  echo 'ref-format: TMPDIR must be outside a repository'
  exit 1
fi
pass=0 fail=0
check() {
  label=$1; shift
  input=
  if [ "${1-}" = --stdin-file ]; then input=$2; shift 2; fi
  if [ -n "$input" ]; then
    git "$@" <"$input" >"$out/go" 2>"$out/ge"; gr=$?
    "$ngit" "$@" <"$input" >"$out/no" 2>"$out/ne"; nr=$?
  else
    git "$@" >"$out/go" 2>"$out/ge"; gr=$?
    "$ngit" "$@" >"$out/no" 2>"$out/ne"; nr=$?
  fi
  if [ "$gr" = "$nr" ] && cmp -s "$out/go" "$out/no" && cmp -s "$out/ge" "$out/ne"; then pass=$((pass + 1)); else
    fail=$((fail + 1)); printf 'FAIL %s (exit %s/%s)\n' "$label" "$gr" "$nr"
    diff -u "$out/go" "$out/no" || :; diff -u "$out/ge" "$out/ne" || :
  fi
}
git init -q -b main "$repo" && cd "$repo" || exit 1
git config user.name Test && git config user.email test@example.com
git config user.useConfigOnly true
git config remote.origin.fetch '+refs/heads/*:refs/remotes/origin/*'
git config branch.main.remote origin
git config branch.main.merge refs/heads/base
printf 'root\n' >file && git add file && git commit -qm 'root café' || exit 1
root_commit=$(git rev-parse HEAD) || exit 1
git branch -M main
git update-ref refs/remotes/origin/main "$root_commit"
git update-ref refs/remotes/origin/base "$root_commit"
git switch -qc 'feature-é' || exit 1
printf 'feature\n' >feature-file && git add feature-file && GIT_AUTHOR_DATE="1700000010 +0000" GIT_COMMITTER_DATE="1700000010 +0000" git commit -qm 'feature ahead' || exit 1
feature=$(git rev-parse HEAD) || exit 1
git update-ref refs/remotes/origin/feature-é "$feature"
git branch --set-upstream-to=origin/main 'feature-é' >/dev/null || exit 1
git switch -q main || exit 1
printf 'main\n' >main-file && git add main-file && GIT_AUTHOR_DATE="1700000020 +0000" GIT_COMMITTER_DATE="1700000020 +0000" git commit -qm 'main ahead' || exit 1
main_commit=$(git rev-parse HEAD) || exit 1
git update-ref refs/remotes/origin/main "$main_commit"
# Merge distinct files so rev-list graph combinations include a real merge.
GIT_AUTHOR_DATE="1700000030 +0000" GIT_COMMITTER_DATE="1700000030 +0000" git merge -qm 'merge feature' 'feature-é' || exit 1
merge_commit=$(git rev-parse HEAD) || exit 1
git tag light "$feature"
git tag -a -m 'annotated note' annotated "$merge_commit"
git branch '長い名前-branch' "$main_commit"

# Ref-filter conditions: nested if/equals/notequals and object/upstream fields.
for fmt in \
 '%(if)%(HEAD)%(then)HEAD%(else)other%(end)' \
 '%(if:equals=*)%(HEAD)%(then)current%(else)not-current%(end)' \
 '%(if:notequals=*)%(HEAD)%(then)not-current%(else)current%(end)' \
 '%(if)%(upstream:track)%(then)tracking%(else)no-track%(end)' \
 '%(if)%(objecttype)%(then)%(objecttype)%(else)missing%(end)' \
 '%(if)%(if)%(HEAD)%(then)yes%(else)no%(end)%(then)outer-yes%(else)outer-no%(end)' \
 '%(if)%(if:equals=commit)%(objecttype)%(then)c%(else)o%(end)%(then)yes%(else)no%(end)' \
 '%(if:equals=main)%(refname:short)%(then)main%(else)other%(end)' \
 '%(if:notequals=main)%(refname:short)%(then)other%(else)main%(end)' \
 '%(if)%(upstream)%(then)%(upstream:track)%(else)none%(end)' \
 '' '%(if)%(then)' '%(if)%(else)x%(end)' '%(if:equals=x)%(refname)%(then)y%(end)'; do
  check "for-each-ref condition $fmt" for-each-ref "--format=$fmt" refs/heads refs/tags
 done
# Widths in both directions, with multibyte literals and each positional field.
for field in refname:short objectname subject HEAD upstream:track objecttype; do
  for width in 8 20 31; do
    check "align left $field $width" for-each-ref "--format=%(align:$width,left)%($field)%(end)" refs/heads refs/tags
    check "align right multibyte $field $width" for-each-ref "--format=%(align:$width,right)長い%($field)%(end)" refs/heads refs/tags
    check "align middle $field $width" for-each-ref "--format=%(align:$width,middle)%($field)%(end)" refs/heads refs/tags
    check "align named $field $width" for-each-ref "--format=%(align:width=$width,position=right)%($field)%(end)" refs/heads refs/tags
  done
done
check 'align negative width' for-each-ref --format='%(align:-8,right)%(refname)%(end)'
check 'align emoji combining tab' for-each-ref --format='%(align:16,right)🚀 é%09%(refname:short)%(end)'
for cmd in for-each-ref branch tag; do
  for fmt in '%(refname:short)' '%(if)%(HEAD)%(then)*%(else)-%(end) %(refname:short)' \
    '%(if:equals=*)%(HEAD)%(then)current%(else)other%(end)' \
    '%(if:notequals=*)%(HEAD)%(then)other%(else)current%(end)' \
    '%(if)%(objecttype)%(then)%(objecttype)%(else)none%(end)' '%(if)%(taggername)%(then)tagger%(else)no-tagger%(end)' \
    '%(if)%(upstream:track)%(then)%(upstream:track)%(else)%(refname:short)%(end)' \
    '%(align:20,right)長い%(refname:short)%(end)' ''; do
    if [ "$cmd" = for-each-ref ]; then check "$cmd format $fmt" "$cmd" "--format=$fmt" refs/heads refs/tags
    elif [ "$cmd" = branch ]; then check "$cmd format $fmt" "$cmd" "--format=$fmt" -a
    else check "$cmd format $fmt" "$cmd" -l "--format=$fmt"; fi
  done
done
for opts in '' '--sort=refname' '--sort=-refname' '--sort=objecttype' '--sort=committerdate' \
  '--omit-empty' '--points-at=HEAD' '--points-at=light' '--contains=HEAD' '--contains=main'; do
  # Intentional word splitting separates option and value.
  # shellcheck disable=SC2086
  check "for-each-ref option $opts" for-each-ref $opts --format='%(refname:short) %(if)%(HEAD)%(then)H%(else)-%(end)'
done
check 'branch points-at' branch --format='%(refname:short)' --points-at=HEAD -a
check 'tag points-at' tag --format='%(refname:short)' --points-at=HEAD
check 'tag contains' tag --format='%(refname:short) %(objecttype)' --contains=HEAD
for cmd in branch tag; do
  for opt in '--sort=refname' '--sort=-refname' '--points-at=HEAD' '--contains=HEAD' '--omit-empty'; do
    # Intentional splitting passes the option as one argument.
    # shellcheck disable=SC2086
    if [ "$cmd" = branch ]; then check "$cmd selector $opt" "$cmd" --format='%(refname:short)' $opt -a; else check "$cmd selector $opt" "$cmd" --format='%(refname:short)' $opt -l; fi
  done
done
check 'branch omit-empty' branch --omit-empty --format='%(if)%(HEAD)%(then)%(refname:short)%(end)' -a
check 'tag omit-empty' tag -l --omit-empty --format='%(if)%(objecttype)%(then)%(refname:short)%(end)'
check 'taggername tags' tag -l --format='%(if)%(taggername)%(then)tagger%(else)no-tagger%(end)'
check 'taggername tags omit-empty' tag -l --omit-empty --format='%(if)%(taggername)%(then)tagger%(end)'
check 'for-each-ref omit-empty' for-each-ref --omit-empty --format='%(if)%(HEAD)%(then)%(refname:short)%(end)' refs/heads
check 'for-each-ref no omit-empty' for-each-ref --omit-empty --no-omit-empty --format='%(refname:short)'
check 'for-each-ref contains default HEAD' for-each-ref --format='%(refname:short)' --contains
check 'for-each-ref no-contains default HEAD' for-each-ref --format='%(refname:short)' --no-contains
check 'for-each-ref merged default HEAD' for-each-ref --format='%(refname:short)' --merged
check 'for-each-ref no-merged default HEAD' for-each-ref --format='%(refname:short)' --no-merged
check 'for-each-ref points-at missing value' for-each-ref --points-at

for atom in refname objectname objecttype subject HEAD upstream upstream:track; do
  check "conditional equals atom $atom" for-each-ref "--format=%(if:equals=main)%($atom)%(then)yes%(else)no%(end)" refs/heads refs/tags
  check "conditional notequals atom $atom" for-each-ref "--format=%(if:notequals=main)%($atom)%(then)yes%(else)no%(end)" refs/heads refs/tags
done
for fmt in '%(if)%(HEAD)%(then)%(align:8,right)%(refname:short)%(end)%(else)%(align:8,left)長い%(refname:short)%(end)%(end)' \
  '%(align:16,right)%(if)%(HEAD)%(then)H%(else)%(refname:short)%(end)%(end)' \
  '%(if:equals=commit)%(objecttype)%(then)commit%(else)object%(end)%(if:notequals=*)%(HEAD)%(then)other%(else)head%(end)'; do
  check "nested alignment and condition $fmt" for-each-ref "--format=$fmt" refs/heads refs/tags
done
# Invalid grammar and option precedence diagnostics.
check 'for-each-ref unknown atom' for-each-ref --format='%(not-an-atom)'
check 'for-each-ref missing end' for-each-ref --format='%(if)%(HEAD)'
check 'for-each-ref unterminated atom usage' for-each-ref --format='leading%(if'
check 'for-each-ref missing end no selected refs' for-each-ref --format='%(if)%(HEAD)' refs/no-such-prefix
check 'for-each-ref missing then' for-each-ref --format='%(if)%(else)x%(end)'
check 'for-each-ref duplicate else' for-each-ref --format='%(if)%(HEAD)%(then)x%(else)y%(else)z%(end)'
check 'for-each-ref unmatched end' for-each-ref --format='%(refname)%(end)'
check 'for-each-ref whitespace condition' for-each-ref --format='%(if)  %(then)y%(else)n%(end)'
check 'branch malformed condition precedence' branch --format='%(if:equals)%(HEAD)%(then)x%(end)' --bad-option
check 'branch unexpected then' branch --format='%(then)x'
check 'branch unexpected else' branch --format='%(else)x'
check 'tag unexpected then' tag -l --format='%(then)x'
check 'tag unexpected else' tag -l --format='%(else)x'
check 'tag malformed alignment' tag -l --format='%(align:wat)%(refname)%(end)'
# Detached HEAD exercises the empty HEAD field.
git checkout -q --detach "$merge_commit" || exit 1
for cmd in for-each-ref branch tag; do
  if [ "$cmd" = for-each-ref ]; then check "$cmd detached HEAD" "$cmd" --format='%(if)%(HEAD)%(then)H%(else)-%(end) %(refname:short)' refs/heads refs/tags
  elif [ "$cmd" = branch ]; then check "$cmd detached HEAD" "$cmd" --format='%(if)%(HEAD)%(then)H%(else)-%(end) %(refname:short)' -a; else check "$cmd detached HEAD" "$cmd" --format='%(if)%(HEAD)%(then)H%(else)-%(end) %(refname:short)' -l; fi
done
# rev-list pretty and format header switches, graph, abbreviation.
for pretty in oneline short medium full fuller raw; do
  check "rev-list oneline pretty $pretty" rev-list --oneline "--pretty=$pretty" -4 HEAD
  check "rev-list graph oneline pretty $pretty" rev-list --graph --oneline "--pretty=$pretty" -4 HEAD
done
for fmt in '%h %s' '%H%n%an <%ae>%n%s' 'format:%h %s' 'tformat:%h %s' \
  'format:%H %s' 'format:%h %s'; do
  check "rev-list format $fmt" rev-list "--format=$fmt" -4 HEAD
  check "rev-list graph format $fmt" rev-list --graph "--format=$fmt" -4 HEAD
done
check 'rev-list no commit header' rev-list --pretty=medium --no-commit-header -4 HEAD
check 'rev-list abbrev commit' rev-list --oneline --abbrev-commit -4 HEAD
check 'rev-list graph abbrev no header' rev-list --graph --pretty=medium --abbrev-commit --no-commit-header -4 HEAD
check 'rev-list no header format' rev-list --format='%h %s' --no-commit-header -4 HEAD

# --count limits the final, sorted ref list.
for count in 0 1 2 4; do
  for sort in refname -refname; do
    check "for-each-ref count $count sort $sort" for-each-ref "--count=$count" "--sort=$sort" --format='%(refname:short)'
  done
done

# Quoting modes quote each expanded atom while leaving surrounding literals
# alone. Supplying more than one mode is an error.
for mode in --shell --perl --python --tcl; do
  for atom in refname:short objectname subject; do
    check "for-each-ref $mode atom $atom" for-each-ref "$mode" "--format=before<%($atom)>after"
  done
done
check 'for-each-ref multiple quote modes' for-each-ref --shell --perl --format='%(refname)'
check 'for-each-ref last enabled quote style' for-each-ref --shell --no-shell --perl --format='%(refname)'

# Refname components support positive and negative stripping.
for modifier in lstrip=0 lstrip=1 lstrip=2 lstrip=-1 lstrip=-2 rstrip=0 rstrip=1 rstrip=2 rstrip=-1 rstrip=-2 strip=0 strip=1 strip=2 strip=-1 strip=-2; do
  for prefix in refs/heads/ refs/tags/ refs/remotes/origin/; do
    check "for-each-ref refname $modifier $prefix" for-each-ref "--format=%(refname:$modifier)" "$prefix"
  done
  check "branch refname $modifier" branch "--format=%(refname:$modifier)" -a
  check "tag refname $modifier" tag -l "--format=%(refname:$modifier)"
done
for field in upstream push symref; do
  for modifier in lstrip=1 lstrip=-1 rstrip=1 rstrip=-1 strip=1 strip=-1; do
    check "for-each-ref $field:$modifier" for-each-ref "--format=%($field:$modifier)" refs/heads refs/tags refs/remotes
  done
done
git symbolic-ref refs/remotes/origin/HEAD refs/remotes/origin/main

# Push/upstream fields and push.default destination selection.
git config branch.main.remote origin
git config branch.main.merge refs/heads/main
git config --unset branch.main.pushRemote || :
git config remote.pushDefault origin
for atom in push push:short push:track push:trackshort push:remotename push:remoteref \
  upstream upstream:remotename upstream:remoteref upstream:track upstream:track,nobracket; do
  check "for-each-ref atom $atom" for-each-ref "--format=%(refname:short)|%($atom)" refs/heads refs/tags
  check "branch atom $atom" branch "--format=%(refname:short)|%($atom)" -a
  check "tag atom $atom" tag -l "--format=%(refname:short)|%($atom)"
done
for push_default in simple current upstream matching; do
  git config push.default "$push_default"
  check "for-each-ref push.default $push_default" for-each-ref --format='%(refname:short)|%(push)|%(push:short)|%(push:track)|%(push:trackshort)' refs/heads
  check "branch push.default $push_default" branch --format='%(refname:short)|%(push)|%(push:short)|%(push:track)|%(push:trackshort)' -a
done
git config push.default simple
git config remote.pushDefault origin
check 'push atom remote.pushDefault' for-each-ref --format='%(push:remotename)|%(push:remoteref)' refs/heads
check 'upstream first branch.merge entry' -c branch.main.merge=refs/heads/base -c push.default=upstream for-each-ref --format='%(upstream)|%(upstream:remoteref)|%(upstream:track,nobracket)|%(push)|%(push:short)' refs/heads/main
git config remote.backup.fetch '+refs/heads/*:refs/remotes/backup/*'
git config remote.backup.push '+refs/heads/main:refs/heads/published'
git update-ref refs/remotes/backup/main "$main_commit"
git update-ref refs/remotes/backup/published "$main_commit"
git config branch.main.pushRemote backup
check 'push atom branch pushRemote' for-each-ref --format='%(push)|%(push:remotename)|%(push:remoteref)' refs/heads/main
check 'push atom explicit remote push refspec' for-each-ref --format='%(push)|%(push:remotename)|%(push:remoteref)' refs/heads/main
for modifier in lstrip=1 lstrip=-1 rstrip=1 rstrip=-1 strip=1 strip=-1; do
  check "push atom modifier $modifier" for-each-ref "--format=%(push:$modifier)" refs/heads/main
done
for cmd in branch tag; do
  fmt='%(upstream:lstrip=1)|%(upstream:rstrip=-1)|%(push:lstrip=1)|%(push:rstrip=-1)|%(symref:lstrip=1)|%(symref:strip=-1)'
  if [ "$cmd" = branch ]; then check 'branch modified upstream push symref atoms' branch "--format=$fmt" -a
  else check 'tag modified upstream push symref atoms' tag -l "--format=$fmt"; fi
done

# A real symbolic ref exercises symref modifiers with a nonempty target.
for modifier in lstrip=1 lstrip=-1 rstrip=1 rstrip=-1 strip=1 strip=-1; do
  check "for-each-ref symref:$modifier" for-each-ref "--format=%(symref:$modifier)" refs/remotes/origin/HEAD
done

# Quoted atoms include shell metacharacters and embedded newlines. The outer
# alignment block must retain quote handling for its contents.
git switch -q main || exit 1
printf '%s\r%s\n' "quote 'double\" slash\\ dollar\$ backtick\` bang! brackets[] braces{}" 'tabbed	field second line' >"$out/quote-message"
git -c user.name=Test -c user.email=test@example.com -c commit.gpgsign=false commit --allow-empty -F "$out/quote-message" -q || exit 1
for mode in --shell --perl --python --tcl; do
  check "for-each-ref $mode quoted contents" for-each-ref "$mode" "--format=before<%(contents)>after" refs/heads
  check "for-each-ref $mode outer block quote" for-each-ref "$mode" "--format=before%(align:40,right)%(contents)%(end)after" refs/heads
  check "for-each-ref $mode nested if and align quote" for-each-ref "$mode" "--format=%(if)%(contents)%(then)%(align:40,right)%(contents)%(end)%(else)empty%(end)" refs/heads
done

# --stdin accepts newline separated patterns and rejects positional patterns.
printf 'refs/heads/main\nrefs/tags/light\nrefs/heads/feature*\n' >"$out/ref-patterns"
for format in '%(refname:short)' '%(refname)|%(objecttype)' '%(refname:lstrip=2)'; do
  check "for-each-ref --stdin $format" --stdin-file "$out/ref-patterns" for-each-ref --stdin "--format=$format"
done
check 'for-each-ref --stdin with positional pattern' --stdin-file "$out/ref-patterns" for-each-ref --stdin --format='%(refname)' refs/heads
printf 'refs/heads/main\r\nrefs/tags/light\r\n' >"$out/ref-patterns-crlf"
check 'for-each-ref --stdin CRLF patterns' --stdin-file "$out/ref-patterns-crlf" for-each-ref --stdin --format='%(refname:short)'
printf 'refs/heads/main' >"$out/ref-patterns-no-final-newline"
check 'for-each-ref --stdin unterminated final pattern' --stdin-file "$out/ref-patterns-no-final-newline" for-each-ref --stdin --format='%(refname:short)'
printf '\nrefs/heads/main\n\n' >"$out/ref-patterns-blank"
check 'for-each-ref --stdin blank patterns' --stdin-file "$out/ref-patterns-blank" for-each-ref --stdin --format='%(refname:short)'
git switch -q main || exit 1
check 'for-each-ref count before omit-empty' for-each-ref --count=1 --sort=refname --omit-empty --format='%(if)%(HEAD)%(then)H%(end)' refs/heads
check 'for-each-ref count before omit-empty reversed sort' for-each-ref --count=1 --sort=-refname --omit-empty --format='%(if)%(HEAD)%(then)H%(end)' refs/heads
# Filtering, case folding, root pseudo-refs, and color controls.
git update-ref refs/heads/Alpha "$root_commit" || exit 1
git update-ref refs/heads/alpha-topic "$feature" || exit 1
git update-ref refs/heads/Alphabet "$main_commit" || exit 1
git update-ref refs/heads/aLPHa "$root_commit" || exit 1
git update-ref 'refs/heads/Ä' "$root_commit" || exit 1
git update-ref refs/heads/Team/One "$feature" || exit 1
git update-ref refs/heads/Team/Sub/Two "$main_commit" || exit 1
git update-ref refs/remotes/Origin/Alpha "$main_commit" || exit 1
git update-ref ORIG_HEAD "$root_commit" || exit 1
printf '%s\t\tbranch ' "$root_commit" >.git/FETCH_HEAD
printf '%s\n' "$root_commit" >.git/MERGE_HEAD
printf '%s\n' "$feature" >.git/PICK_HEAD
printf '%s\n' "$main_commit" >.git/OTHER_HEAD
printf '%s\n' "$main_commit" >.git/A1_HEAD
for exclusion in \
  refs/heads/main refs/heads/Alpha 'refs/heads/alpha*' 'refs/heads/*topic' \
  'refs/remotes/*/Alpha' refs/tags/light refs/heads/no-match; do
  check "for-each-ref exclude $exclusion" for-each-ref "--exclude=$exclusion" --format='%(refname)' refs
done
check 'for-each-ref repeated excludes prefix and glob' for-each-ref --exclude=refs/heads/main '--exclude=refs/heads/alpha*' --format='%(refname)' refs
check 'for-each-ref repeated excludes glob and prefix' for-each-ref '--exclude=refs/heads/*topic' --exclude=refs/tags --format='%(refname)' refs
check 'for-each-ref exclude slash prefix without Team leaf' for-each-ref --exclude=refs/heads/Team --format='%(refname)' refs/heads
check 'for-each-ref exclude single-star nested refs' for-each-ref '--exclude=refs/heads/Team/*' --format='%(refname)' refs/heads
check 'for-each-ref exclude double-star nested refs' for-each-ref '--exclude=refs/heads/Team/**' --format='%(refname)' refs/heads
check 'for-each-ref exclude prefix then no-exclude' for-each-ref --exclude=refs/heads/Team --no-exclude --format='%(refname)' refs/heads
check 'for-each-ref no-exclude then exclude' for-each-ref --no-exclude --exclude=refs/heads/Team --format='%(refname)' refs/heads
check 'for-each-ref empty exclude leaves refs' for-each-ref --exclude= --format='%(refname)' refs/heads
check 'for-each-ref exclude with sort and count' for-each-ref --exclude=refs/heads/main --sort=refname --count=3 --format='%(refname:short)' refs
check 'for-each-ref excludes with reverse sort and count' for-each-ref '--exclude=refs/heads/alpha*' --sort=-refname --count=2 --format='%(refname:short)' refs
check 'for-each-ref nested exclude before count' for-each-ref '--exclude=refs/heads/Team/**' --sort=refname --count=4 --format='%(refname)' refs/heads
check 'for-each-ref exclude with positional pattern' for-each-ref --exclude=refs/heads/main --format='%(refname)' refs/heads
check 'for-each-ref exclude and stdin patterns' --stdin-file "$out/ref-patterns" for-each-ref --stdin --exclude=refs/heads/main --format='%(refname:short)'
for pattern in refs/heads/alpha refs/heads/ALPHA refs/heads/ALP refs/remotes/origin/alpha; do
  check "for-each-ref case-sensitive pattern $pattern" for-each-ref --format='%(refname)' "$pattern"
  check "for-each-ref ignore-case pattern $pattern" for-each-ref --ignore-case --format='%(refname)' "$pattern"
done
check 'for-each-ref ignore-case branch prefix' for-each-ref --ignore-case --format='%(refname)' refs/heads/aLpHa
check 'for-each-ref ignore-case glob pattern' for-each-ref --ignore-case --format='%(refname)' 'refs/heads/a*'
check 'for-each-ref ignore-case with excludes' for-each-ref --ignore-case --exclude=refs/heads/ALPHA --format='%(refname)' refs/heads/alpha
check 'for-each-ref ignore-case with sort' for-each-ref --ignore-case --sort=refname --format='%(refname)' refs/heads
check 'for-each-ref ignore-case reverse sort' for-each-ref --ignore-case --sort=-refname --format='%(refname)' refs/heads
check 'for-each-ref ignore-case sort count pattern' for-each-ref --ignore-case --sort=refname --count=2 --format='%(refname)' refs/heads/a
check 'for-each-ref ignore-case excludes sort count pattern' for-each-ref --ignore-case --exclude=refs/heads/ALPHA --sort=refname --count=2 --format='%(refname)' refs/heads/a
check 'for-each-ref ignore-case glob sort count pattern' for-each-ref --ignore-case --sort=refname --count=4 --format='%(refname)' 'refs/heads/a*'
check 'for-each-ref no-ignore-case sort pattern' for-each-ref --no-ignore-case --sort=refname --format='%(refname)' refs/heads/A
check 'for-each-ref ignore-case then no-ignore-case pattern' for-each-ref --ignore-case --no-ignore-case --format='%(refname)' refs/heads/a
check 'for-each-ref no-ignore-case then ignore-case pattern' for-each-ref --no-ignore-case --ignore-case --format='%(refname)' refs/heads/a
check 'for-each-ref ignore-case remains ASCII-only for Unicode pattern' for-each-ref --ignore-case --format='%(refname)' 'refs/heads/ä'
check 'for-each-ref ignore-case sort count with equal-case refs' for-each-ref --ignore-case --sort=refname --count=4 --format='%(refname)' refs/heads/a
check 'for-each-ref ignore-case reverse sort count with equal-case refs' for-each-ref --ignore-case --sort=-refname --count=4 --format='%(refname)' refs/heads/a
check 'for-each-ref ignore-case default ordering' for-each-ref --ignore-case --format='%(refname)' refs/heads
check 'for-each-ref ignore-case duplicate object sort fallback' for-each-ref --ignore-case --sort=objectname --sort=refname --format='%(refname)' refs/heads
check 'for-each-ref case-sensitive duplicate object sort fallback' for-each-ref --no-ignore-case --sort=objectname --sort=refname --format='%(refname)' refs/heads
check 'for-each-ref ignore-case tied sort keys refname fallback' for-each-ref --ignore-case --sort=objectname --sort=subject --format='%(refname)' refs/heads
check 'for-each-ref case-sensitive tied sort keys refname fallback' for-each-ref --no-ignore-case --sort=objectname --sort=subject --format='%(refname)' refs/heads
check 'for-each-ref no-sort clears reverse sort' for-each-ref --sort=-refname --no-sort --format='%(refname)' refs/heads
check 'for-each-ref no-sort clears sort before count' for-each-ref --sort=-refname --no-sort --count=3 --format='%(refname)' refs/heads
check 'for-each-ref no-points-at clears selector' for-each-ref --points-at=HEAD --no-points-at --format='%(refname)' refs
check 'for-each-ref no-points-at before selector' for-each-ref --no-points-at --points-at=HEAD --format='%(refname)' refs
check 'for-each-ref no-points-at with sort and count' for-each-ref --points-at=HEAD --no-points-at --sort=refname --count=3 --format='%(refname)' refs
check 'for-each-ref invalid sort with singleton pattern' for-each-ref --sort=not-a-field --format='%(refname)' refs/heads/Alpha
check 'for-each-ref include root refs' for-each-ref --include-root-refs --format='%(refname)|%(objectname)|%(objecttype)'
check 'for-each-ref include root refs explicit roots' for-each-ref --include-root-refs --format='%(refname)' HEAD ORIG_HEAD
check 'for-each-ref include root refs with root pseudo content' for-each-ref --include-root-refs --format='%(refname)|%(objectname)|%(symref)'
check 'for-each-ref root refs skip fetch and merge heads' for-each-ref --include-root-refs --format='%(refname)' FETCH_HEAD MERGE_HEAD A1_HEAD
check 'for-each-ref root refs accept pick head' for-each-ref --include-root-refs --format='%(refname)' PICK_HEAD
check 'for-each-ref root refs accept arbitrary other head' for-each-ref --include-root-refs --format='%(refname)' OTHER_HEAD
printf 'ref: BAD_HEAD\n' >.git/BAD_HEAD
check 'for-each-ref root refs skip bad self-symref' for-each-ref --include-root-refs --format='%(refname)|%(symref)'
check 'for-each-ref include root refs with sort' for-each-ref --include-root-refs --sort=refname --format='%(refname)' refs/heads
check 'for-each-ref include root refs with count' for-each-ref --include-root-refs --sort=refname --count=4 --format='%(refname)'
check 'for-each-ref include root refs with exclude' for-each-ref --include-root-refs --exclude=ORIG_HEAD --format='%(refname)'
check 'for-each-ref root refs disabled after enabling' for-each-ref --include-root-refs --no-include-root-refs --format='%(refname)'
check 'for-each-ref include root refs ignore-case pattern' for-each-ref --include-root-refs --ignore-case --format='%(refname)' head
check 'for-each-ref color atom default non-tty' for-each-ref --format='a%(color:red)b%(refname:short)%(color:reset)c' refs/heads
check 'for-each-ref color always non-tty' for-each-ref --color=always --format='a%(color:red)b%(refname:short)%(color:reset)c' refs/heads
check 'for-each-ref color never' for-each-ref --color=never --format='a%(color:red)b%(refname:short)%(color:reset)c' refs/heads
check 'for-each-ref color auto non-tty' for-each-ref --color=auto --format='a%(color:red)b%(refname:short)%(color:reset)c' refs/heads
check 'for-each-ref color bare non-tty' for-each-ref --color --format='a%(color:red)b%(refname:short)%(color:reset)c' refs/heads
check 'for-each-ref no color' for-each-ref --no-color --format='a%(color:red)b%(refname:short)%(color:reset)c' refs/heads
check 'for-each-ref no-color after always' for-each-ref --color=always --no-color --format='%(color:red)red%(color:reset)' refs/heads
check 'for-each-ref color auto with line ending reset' for-each-ref --color=auto --format='%(color:green)%(refname:short)%(color:reset)\n' refs/heads
check 'for-each-ref color always auto-reset at end of line' for-each-ref --color=always --format='%(color:green)%(refname:short)\n' refs/heads
check 'for-each-ref shell quote implicit color reset' for-each-ref --shell --color=always --format='%(color:red)%(refname:short)' refs/heads
check 'for-each-ref invalid color atom' for-each-ref --color=always --format='%(color:not-a-real-color)%(refname)'
check 'for-each-ref invalid color atom with no matches' for-each-ref --color=always --format='%(color:not-a-real-color)%(refname)' refs/no-match
check 'for-each-ref color always sort count pattern' for-each-ref --color=always --sort=refname --count=2 --format='%(color:green)%(refname)%(color:reset)' refs/heads/a
check 'for-each-ref color always with exclude' for-each-ref --color=always --exclude=refs/heads/Alpha --format='%(color:yellow)%(refname)%(color:reset)' refs/heads
git config color.ui always || exit 1
check 'for-each-ref color configured default non-tty' for-each-ref --format='%(color:cyan)%(refname)%(color:reset)' refs/heads
check 'for-each-ref color configured auto' for-each-ref --color=auto --format='%(color:cyan)%(refname)%(color:reset)' refs/heads
check 'for-each-ref color configured always' for-each-ref --color=always --format='%(color:cyan)%(refname)%(color:reset)' refs/heads
git config --unset color.ui
check 'for-each-ref include root refs attached HEAD' for-each-ref --include-root-refs --format='%(refname)|%(symref)' HEAD
: >.git/MERGE_HEAD
git checkout -q --detach "$merge_commit" || exit 1
check 'for-each-ref include root refs detached HEAD' for-each-ref --include-root-refs --format='%(refname)|%(symref)' HEAD
git symbolic-ref HEAD refs/heads/unborn || exit 1
check 'for-each-ref include root refs unborn HEAD' for-each-ref --include-root-refs --format='%(refname)|%(symref)' HEAD
git symbolic-ref HEAD refs/heads/main || exit 1
check 'for-each-ref help stdout' for-each-ref -h
printf 'ref-format: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
