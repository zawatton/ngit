#!/bin/bash
# mergetool-tools.sh NGIT: every built-in merge tool and the Vim layouts, git against ngit.
# Stand-in programs print their arguments.  Each tool gets a conflict with and one without a base.
N=$(realpath "${1:?ngit executable required}"); D=$(mktemp -d) || exit 1; trap 'rm -rf "$D"' EXIT; cd "$D" || exit 1
mkdir p home; export HOME=$D/home GIT_CONFIG_NOSYSTEM=1 LC_ALL=C TMPDIR=$D
git mergetool --tool-help 2>/dev/null | grep -oE '^\s+[a-z0-9]+ ' | tr -d ' \t' | sort -u > tools
for t in $(cat tools) compare bcomp bcompare vim gvim nvim emacs tortoisegitmerge code; do
    printf '#!/bin/sh\necho "T ${0##*/}"; for a; do printf "[%%s]" "$a"; done | sed "s/_[0-9][0-9]*/_N/g"; echo\n' > p/$t; chmod +x p/$t
done
PATH=$D/p:$PATH; export PATH
g() { git -C T -c user.name=a -c user.email=a@example.invalid "$@" >/dev/null 2>&1; }
git init -q T; echo 1 >T/a; g add .; g commit -m 1; g checkout -b o; echo 2 >T/a; echo o >T/both; g add .; g commit -m 2
g checkout -; echo 3 >T/a; echo m >T/both; g add .; g commit -m 3; g merge o
one() { # ID CONFIG TOOL FILE
    for b in git "$N"; do
        n=git; [ "$b" = git ] || n=ngit
        cp -a T $1.$n
        (cd $1.$n || exit; yes | "$b" $2 mergetool -y -t $3 $4 2>&1; echo "rc $?"; ls; cat $4; git ls-files -u | wc -l) |
            grep -v "^error: invalid path '.*_BASE_" | sed "s#$D##g; s/_[0-9][0-9]*/_N/g; s/ngit/git/g" > $1.o.$n
    done
    if cmp -s $1.o.git $1.o.ngit; then echo same; else echo "DIFF $2 $3 $4"; diff $1.o.git $1.o.ngit | head -6 | cut -c1-300; fi > $1.res
}
L=mergetool.vimdiff.layout i=0
{
    while read -r t; do echo "-c x.y=z $t"; done < tools
    for l in '(LOCAL,BASE,REMOTE)/MERGED' '@LOCAL,REMOTE' 'LOCAL,MERGED,REMOTE' MERGED '(LOCAL,REMOTE)/MERGED+BASE,MERGED' LOCAL/REMOTE \
             '(LOCAL/BASE/REMOTE),MERGED' '@MERGED+LOCAL,REMOTE' junk 'LOCAL/BASE,REMOTE/MERGED' '((LOCAL))' 'LOCAL,(BASE,REMOTE)' \
             '@REMOTE,LOCAL' '(@BASE,LOCAL)/MERGED' '@LOCAL+@REMOTE' LOCAL,FOO "LOCAL,it's"; do echo "-c $L=$l vimdiff"; done
    echo "-c $L=MERGED nvimdiff"; echo "-c mergetool.nvimdiff.layout=MERGED nvimdiff"
    echo "-c mergetool.nvimdiff.layout=MERGED gvimdiff"; echo "-c $L=MERGED vimdiff1"
    echo "-c mergetool.meld.path=/nonexistent meld"
} > cases
while read -r c v t; do for f in a both; do
    i=$((i + 1)); one c$i "$c $v" $t $f & [ $((i % ${WORKERS:-6})) = 0 ] && wait
done; done < cases
wait
cat c*.res | grep -v '^same'; s=$(cat c*.res | grep -c '^same'); echo "mergetool-tools: $i cases, $((i - s)) differ"
[ $i -gt 0 ] && [ $s = $i ]
