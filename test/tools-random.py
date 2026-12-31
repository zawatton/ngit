#!/usr/bin/env python3
"""Compare ngit's tool commands with Git on random cases."""
import os
import random
import shutil
import subprocess
import sys
import time


def run(argv, cwd, env):
    p = subprocess.run(argv, cwd=cwd, env=env, stdin=subprocess.DEVNULL,
                       capture_output=True, timeout=30)
    return p.returncode, p.stdout, p.stderr


def snapshot(root):
    result = {}
    for base, dirs, files in os.walk(root, followlinks=False):
        for name in dirs + files:
            path = os.path.join(base, name)
            rel = os.path.relpath(path, root)
            st = os.lstat(path)
            if os.path.islink(path):
                value = ("link", os.readlink(path))
            elif os.path.isfile(path):
                with open(path, "rb") as stream:
                    value = ("file", st.st_mode & 0o777, stream.read())
            else:
                value = ("dir", st.st_mode & 0o777)
            result[rel] = value
    return result


def one_case(seed, case, ngit, root, home):
    rng = random.Random((seed << 20) + case)
    template = os.path.join(root, "template")
    gitdir = os.path.join(root, "git")
    ngitdir = os.path.join(root, "ngit")
    os.mkdir(template)
    env = dict(os.environ, HOME=home, GIT_CONFIG_GLOBAL="/dev/null",
               GIT_CONFIG_NOSYSTEM="1", LC_ALL="C", GIT_PAGER="cat",
               PAGER="cat", GIT_TERMINAL_PROMPT="0", GIT_OPTIONAL_LOCKS="0")
    choices = ["old", "with space", "utf8-é", "same", "dash-name"]
    left, right = rng.sample(choices, 2)
    left_data = rng.choice([b"", b"a\n", b"old\x00bytes", b"snow \xe2\x98\x83\n"])
    right_data = left_data if rng.randrange(4) == 0 else rng.choice(
        [b"", b"b\n", b"new\x00bytes", b"new \xc3\xa9\n"])
    with open(os.path.join(template, left), "wb") as stream:
        stream.write(left_data)
    with open(os.path.join(template, right), "wb") as stream:
        stream.write(right_data)
    worktree_case = bool(rng.randrange(2))
    dir_case = worktree_case and rng.randrange(3) == 0
    tool_status = rng.choice([0, 0, 2])
    paths = '"old" "with space" "utf8-é" "same" "dash-name"'
    common = ('if [ -d "$LOCAL" ]; then for n in ' + paths + '; do '
              'if [ -f "$LOCAL/$n" ]; then printf "D:%s:" "$n"; '
              'if [ -L "$REMOTE/$n" ]; then printf "LINK:"; else printf "COPY:"; fi; '
              'cat "$LOCAL/$n"; printf "|"; cat "$REMOTE/$n"; printf "\\n"; fi; done; '
              'for n in ' + paths + '; do if [ -f "$REMOTE/$n" ]; then printf edited > "$REMOTE/$n"; fi; done; '
              'else printf "LOCAL="; cat "$LOCAL"; printf "|REMOTE="; cat "$REMOTE"; printf "\\n"; fi; ')
    tool_command = ('printf "COUNT=%s/%s:MERGED=%s:BASE=%s:" '
                    '"$GIT_DIFF_PATH_COUNTER" "$GIT_DIFF_PATH_TOTAL" "$MERGED" "$BASE"; '
                    + common + 'exit ' + str(tool_status))
    gui_command = ('printf "GUI:COUNT=%s/%s:" "$GIT_DIFF_PATH_COUNTER" "$GIT_DIFF_PATH_TOTAL"; '
                   + common + 'exit ' + str(tool_status))
    trust_config = bool(rng.randrange(2))
    trust_option = rng.choice([[], ["--trust-exit-code"], ["--no-trust-exit-code"]])
    prompt_config = bool(rng.randrange(2))
    prompt_option = rng.choice([[], ["--no-prompt"], ["--prompt"]])
    shutil.copytree(template, gitdir, copy_function=os.link)
    shutil.copytree(template, ngitdir, copy_function=os.link)
    for directory in (gitdir, ngitdir):
        status, out, err = run(["git", "init", "-q"], directory, env)
        if status:
            return ("setup", status, out, err)
        run(["git", "config", "diff.tool", "probe"], directory, env)
        run(["git", "config", "difftool.probe.cmd",
             tool_command],
            directory, env)
        run(["git", "config", "diff.guitool", "probe-gui"], directory, env)
        run(["git", "config", "difftool.probe-gui.cmd", gui_command],
            directory, env)
        run(["git", "config", "difftool.trustExitCode",
             "true" if trust_config else "false"], directory, env)
        run(["git", "config", "difftool.prompt",
             "true" if prompt_config else "false"], directory, env)
        if worktree_case:
            run(["git", "add", "--", left, right], directory, env)
            changed_left = right_data if left_data != right_data else b"updated-left\n"
            changed_right = b"updated-right\n"
            for name, data in ((left, changed_left), (right, changed_right)):
                os.unlink(os.path.join(directory, name))
                with open(os.path.join(directory, name), "wb") as stream:
                    stream.write(data)
    if worktree_case:
        shutil.copy2(os.path.join(gitdir, ".git", "index"),
                     os.path.join(ngitdir, ".git", "index"))
    mode = rng.randrange(5)
    dir_case = dir_case and mode <= 2
    if mode == 0:
        option = ["--tool=probe"]
    elif mode == 1:
        option = ["-t", "probe"]
    elif mode == 2:
        option = []
    else:
        option = ["-x", 'printf "EXT:LOCAL="; cat "$LOCAL"; printf "|REMOTE="; cat "$REMOTE"; printf "\\n"']
    gui = bool(rng.randrange(2)) and mode <= 2
    if gui:
        option = [rng.choice(["--gui", "-g"])] + option
    option += trust_option + prompt_option
    if worktree_case:
        args = ["difftool"] + option
        if dir_case:
            args += ["--dir-diff", rng.choice(["--symlinks", "--no-symlinks"])]
        if rng.randrange(3) == 0:
            args += ["--rotate-to=" + rng.choice([left, right])]
        if rng.randrange(3) == 0:
            args += ["--skip-to", rng.choice([left, right])]
    else:
        args = ["difftool", "--no-index"] + option + ["--", left, right]
    before_git, before_ngit = snapshot(gitdir), snapshot(ngitdir)
    want = run(["git"] + args, gitdir, env)
    got = run([ngit] + args, ngitdir, env)
    after_git, after_ngit = snapshot(gitdir), snapshot(ngitdir)
    if want != got or before_git != before_ngit or after_git != after_ngit:
        changed = sorted(name for name in set(before_git) | set(after_git)
                         if before_git.get(name) != after_git.get(name))
        cross = sorted(name for name in set(before_git) | set(before_ngit)
                       if before_git.get(name) != before_ngit.get(name))
        return (args, want, got, changed, cross)
    return None


DIFFTOOL_HAND = (
    ('help', '-h'),
    ('built-in and configured tools', '--tool-help'),
    ('negate tool help', '--tool-help --no-tool-help --cached'),
    ('worktree file pairs', '-y'),
    ('explicit command', '-tprobe -y HEAD'),
    ('reset explicit tool', '--tool=bad --no-tool -y'),
    ('select graphical tool', '--gui --no-prompt'),
    ('disable graphical tool', '-g --no-gui -y'),
    ('prompt', '--prompt HEAD'),
    ('read a negative response before accepting the next file', '--prompt'),
    ('external command', '-x standin -y'),
    ('reset external command', '--extcmd=standin --no-extcmd -y'),
    ('trust exit code', '--trust-exit-code --tool=fails -y'),
    ('ignore exit code', '--no-trust-exit-code --tool=fails -y'),
    ('mutually exclusive tool and extcmd', '--tool=probe --extcmd=standin'),
    ('mutually exclusive gui and extcmd', '--gui --extcmd=standin'),
    ('mutually exclusive gui and tool', '--gui --tool=probe'),
    ('directory copies and copy-back', '-d --no-symlinks --tool=edit'),
    ('directory links and copy-back', '--dir-diff --symlinks --tool=edit'),
    ('reset directory comparison', '--dir-diff --no-dir-diff -y'),
    ('compare independent files', '--no-index -y -- a "b c"'),
    ('reset independent comparison', '--no-index --index -y -- a'),
    ('independent comparison with missing file', '--no-index -y a absent'),
    ('independent comparison with extra operand', '--no-index -y a "b c" d/x'),
    ('invalid directory independent comparison', '--dir-diff --no-index a "b c"'),
    ('rotate the queue', '-y --rotate-to=d/x'),
    ('skip in the queue', '-y --skip-to=d/x'),
    ('revisions', '-y HEAD~1 HEAD'),
    ('revision range', '-y HEAD~2..HEAD'),
    ('missing revision before separator', '-y nonexistent -- a'),
    ('unknown option passed to diff', '--nonesuch'),
    ('ambiguous option prefix passed to diff', '--too'),
    ('required tool argument missing', '--tool'),
    ('explicit empty tool argument', '--tool='),
    ('tool present as a path after separator', '-y -- --tool-help'),
    ('path with octal quoting', '-y -- café'),
    ('formatted diff', '--stat'),
    ('quiet diff', '--quiet'),
    ('output directory missing', '--output=absent/out -y'),
)


def hand_difftool(git, ngit, keep):
    import shlex

    root = os.path.abspath('difftool-hand')
    os.mkdir(root)
    repo = os.path.join(root, 'r')
    saved = os.path.join(root, 'initial')
    home = os.path.join(root, 'home')
    tools = os.path.join(root, 'path')
    os.mkdir(repo)
    os.mkdir(home)
    os.mkdir(tools)
    standin = os.path.join(tools, 'standin')
    with open(standin, 'w') as stream:
        stream.write('#!/bin/sh\nprintf "standin:%s/%s:%s:%s\\n" '
                     '"$GIT_DIFF_PATH_COUNTER" "$GIT_DIFF_PATH_TOTAL" "$MERGED" "$BASE"\n')
    os.chmod(standin, 0o755)
    env = dict(os.environ, HOME=home, PATH=tools + os.pathsep + os.environ['PATH'],
               GIT_CONFIG_GLOBAL=os.devnull, GIT_CONFIG_NOSYSTEM='1', LC_ALL='C',
               GIT_OPTIONAL_LOCKS='0', GIT_AUTHOR_NAME='A', GIT_AUTHOR_EMAIL='a@example.com',
               GIT_COMMITTER_NAME='C', GIT_COMMITTER_EMAIL='c@example.com',
               GIT_AUTHOR_DATE='1700000000 +0000', GIT_COMMITTER_DATE='1700000000 +0000')

    def setup(*args):
        subprocess.run([git, *args], cwd=repo, env=env, capture_output=True, check=True)

    setup('init', '-q', '-b', 'main')
    setup('config', 'diff.tool', 'probe')
    setup('config', 'diff.guitool', 'graphical')
    setup('config', 'difftool.probe.cmd', 'standin')
    setup('config', 'difftool.graphical.cmd', 'echo graphical; standin')
    setup('config', 'difftool.fails.cmd', 'standin; exit 5')
    setup('config', 'difftool.edit.cmd', 'printf edited > "$REMOTE/a"')
    paths = ('a', 'b c', 'd/x', '--tool-help', 'café')
    os.mkdir(os.path.join(repo, 'd'))
    for i in range(4):
        for name in paths:
            with open(os.path.join(repo, name), 'w', encoding='utf-8') as stream:
                stream.write(f'{i} {name}\n')
        if i < 3:
            setup('add', '--', '.')
            setup('commit', '-qm', f'commit {i}')
    shutil.copytree(repo, saved)
    differences = 0
    for n, (description, options) in enumerate(DIFFTOOL_HAND, 1):
        result = []
        args = ['difftool', *shlex.split(options)]
        for command in (git, ngit):
            shutil.rmtree(repo)
            shutil.copytree(saved, repo)
            p = subprocess.run([command, *args], cwd=repo, env=env,
                               input=b'n\ny\ny\ny\ny\n', capture_output=True, timeout=30)
            result.append((p.returncode, p.stdout, p.stderr, snapshot(repo)))
        want, got = result
        if want != got:
            differences += 1
            print(f'hand case {n}, {description}: {args!r}')
            print(f'  git {want[:3]!r}\n  ngit {got[:3]!r}')
            if want[3] != got[3]:
                print('  repository state differs')
            if keep:
                shutil.copytree(repo, os.path.join(root, f'failure-{n}'))
    print(f'{len(DIFFTOOL_HAND)} hand cases, {differences} differences')
    if keep:
        print(f'kept {root}')
    else:
        shutil.rmtree(root)
    return int(differences != 0)


MERGETOOL_HAND = (
    ('help', '-h', b''),
    ('built-in and configured tools', '--tool-help', b''),
    ('selected file', '--tool=take a', b''),
    ('selected files in reverse order', '-t take -y "b c" a', b''),
    ('added on each side', '--tool=take -y both', b''),
    ('modified against deleted, keep', '--tool=take -y del', b'm\n'),
    ('modified against deleted, remove', '--tool=take -y del', b'd\n'),
    ('modified against deleted, abort', '--tool=take -y del', b'a\n'),
    ('select local symbolic link', '--tool=take -y link', b'l\n'),
    ('select remote symbolic link', '--tool=take -y link', b'r\n'),
    ('ordinary prompt', '--tool=take --prompt a', b'\n'),
    ('ordinary prompt EOF', '--tool=take --prompt a', b''),
    ('no prompt flag', '--tool=take --no-prompt a', b''),
    ('override configured prompt', '-c mergetool.prompt=true + -t take -y a', b''),
    ('trust a success status', '-c mergetool.take.trustExitCode=true + -t take a', b''),
    ('trust a failure status', '-c mergetool.fail.trustExitCode=true + -t fail a', b''),
    ('skip a failed resolution', '-c mergetool.fail.trustExitCode=true + -t fail a both', b'n\n'),
    ('temporary files on failure', '-c mergetool.keepTemporaries=true -c mergetool.fail.trustExitCode=true + -t fail a', b''),
    ('temporary directory', '-c mergetool.writeToTemp=true + -t take a', b''),
    ('no backup file', '-c mergetool.keepBackup=false + -t take a', b''),
    ('hide resolved hunks', '-c mergetool.hideResolved=true + -t take a', b''),
    ('graphical tool', '--gui a', b''),
    ('cancel graphical tool', '-g --no-gui a', b''),
    ('an order file', '-Oorder --tool=take a "b c"', b''),
    ('missing order file', '-Oabsent --tool=take a', b''),
    ('folder argument', '--tool=take -y -- dir', b''),
    ('missing path', '--tool=take -- missing', b''),
    ('no matching conflicts', '--tool=take -- order', b''),
    ('unknown option', '--no-unknown', b''),
    ('unsupported option prefix', '--too=take', b''),
    ('empty tool name falls back to config', '--tool= a', b''),
    ('missing tool operand', '-t', b''),
    ('UTF-8 path', '--tool=take -y -- café', b''),
)


def hand_mergetool(git, ngit, keep):
    import re
    import shlex

    root = os.path.abspath('mergetool-hand')
    os.mkdir(root)
    repo = os.path.join(root, 'r')
    saved = os.path.join(root, 'initial')
    home = os.path.join(root, 'home')
    temp = os.path.join(root, 'tmp')
    os.mkdir(repo)
    os.mkdir(home)
    os.mkdir(temp)
    env = dict(os.environ, HOME=home, TMPDIR=temp,
               GIT_CONFIG_GLOBAL=os.devnull, GIT_CONFIG_NOSYSTEM='1', LC_ALL='C',
               GIT_OPTIONAL_LOCKS='0', GIT_ALLOW_PROTOCOL='file',
               GIT_AUTHOR_NAME='A', GIT_AUTHOR_EMAIL='a@example.com',
               GIT_COMMITTER_NAME='C', GIT_COMMITTER_EMAIL='c@example.com',
               GIT_AUTHOR_DATE='1700000000 +0000', GIT_COMMITTER_DATE='1700000000 +0000')

    def command(*args, check=True):
        return subprocess.run([git, *args], cwd=repo, env=env, capture_output=True, check=check)

    def write(name, data):
        with open(os.path.join(repo, name), 'w', encoding='utf-8') as stream:
            stream.write(data)

    command('init', '-q', '-b', 'main')
    command('config', 'merge.tool', 'take')
    command('config', 'merge.guitool', 'take')
    command('config', 'mergetool.take.cmd', 'cat "$LOCAL" > "$MERGED"')
    command('config', 'mergetool.fail.cmd', 'cat "$REMOTE" > "$MERGED"; exit 1')
    command('config', 'mergetool.take.trustExitCode', 'true')
    os.mkdir(os.path.join(repo, 'dir'))
    files = ('a', 'b c', 'café', 'dir/a', 'del')
    write('order', 'b c\na\n')
    for name in files:
        write(name, 'common\nancestor\nend\n')
    command('add', '--', '.')
    command('commit', '-qm', 'ancestor')
    command('branch', 'other')
    for branch in ('main', 'other'):
        command('checkout', '-q', branch)
        for name in (*files, 'both'):
            if name != 'del' or branch == 'main':
                write(name, f'common\n{branch}\nend\n')
        if branch == 'other':
            os.unlink(os.path.join(repo, 'del'))
        os.symlink('a' if branch == 'main' else 'b c', os.path.join(repo, 'link'))
        command('add', '--', '.')
        command('commit', '-qm', branch)
    command('checkout', '-q', 'main')
    merge = command('merge', '--no-edit', 'other', check=False)
    if merge.returncode != 1:
        raise RuntimeError(merge)
    shutil.copytree(repo, saved, symlinks=True)

    def normalize(value):
        return re.sub(rb'(_(?:BASE|LOCAL|REMOTE|BACKUP)_)\d+',
                      rb'\1N', value)

    differences = 0
    for n, (description, options, answers) in enumerate(MERGETOOL_HAND, 1):
        cfg, separator, opts = options.partition(' + ')
        args = [*shlex.split(cfg), 'mergetool', *shlex.split(opts)] if separator else [
            'mergetool', *shlex.split(cfg)]
        result = []
        for executable in (git, ngit):
            shutil.rmtree(repo)
            shutil.copytree(saved, repo, symlinks=True)
            p = subprocess.run([executable, *args], cwd=repo, env=env,
                               input=answers, capture_output=True, timeout=30)
            state = {os.fsdecode(normalize(os.fsencode(k))): v for k, v in snapshot(repo).items()}
            state[os.path.join('.git', 'index')] = (
                command('ls-files', '--stage', '-z').stdout,
                command('ls-files', '--resolve-undo', '-z').stdout)
            result.append((p.returncode, normalize(p.stdout), normalize(p.stderr), state))
        want, got = result
        if want != got:
            differences += 1
            print(f'hand case {n}, {description}: {args!r}')
            print(f'  git {want[:3]!r}\n  ngit {got[:3]!r}')
            if want[3] != got[3]:
                changed = sorted(k for k in want[3].keys() | got[3].keys()
                                 if want[3].get(k) != got[3].get(k))
                print(f'  repository files differ {changed!r}')
            if keep:
                shutil.copytree(repo, os.path.join(root, f'failure-{n}'), symlinks=True)
    print(f'{len(MERGETOOL_HAND)} mergetool hand cases, {differences} differences')
    if keep:
        print(f'kept {root}')
    else:
        shutil.rmtree(root)
    return int(differences != 0)


FILTER_BRANCH_HAND = (
    ('help', '-h'),
    ('default revision set', '--msg-filter "sed s/change/changed/"'),
    ('explicit revision', '--msg-filter "sed s/change/changed/" HEAD'),
    ('two-dot range', '--msg-filter "sed s/change/changed/" HEAD~2..HEAD'),
    ('all refs', '--msg-filter "sed s/change/changed/" -- --all'),
    ('path restriction', '--msg-filter "sed s/change/changed/" -- main -- d'),
    ('tag revision', '--msg-filter "sed s/change/changed/" marked'),
    ('missing revision', '--msg-filter cat no-ref'),
    ('raw commit selection without a ref', '--msg-filter cat HEAD~1'),
    ('empty filter', 'HEAD'),
    ('subdirectory filter', '--subdirectory-filter d HEAD'),
    ('missing subdirectory', '--subdirectory-filter absent HEAD'),
    ('setup and message filter', '--setup "helper () { sed s/change/changed/; }" --msg-filter helper HEAD'),
    ('environment filter', '--env-filter "GIT_AUTHOR_NAME=rewrite; export GIT_AUTHOR_NAME" HEAD'),
    ('tree filter', '--tree-filter "rm a; printf new >new" HEAD'),
    ('failing tree filter', '--tree-filter false HEAD'),
    ('index filter', '--index-filter "git rm -q --cached --ignore-unmatch a" HEAD'),
    ('parent filter', '--parent-filter cat HEAD'),
    ('commit filter', '--commit-filter \'git_commit_non_empty_tree "$@"\' HEAD'),
    ('commit filter skipping all commits', '--commit-filter \'skip_commit "$@"\' HEAD'),
    ('tag name filter', '--msg-filter "sed s/change/changed/" --tag-name-filter "sed s/^/new-/" HEAD'),
    ('prune empty', '--index-filter "git rm -q --cached --ignore-unmatch a" --prune-empty HEAD'),
    ('original namespace', '--original refs/pre-rewrite --msg-filter "sed s/change/changed/" HEAD'),
    ('explicit temporary directory', '-d scratch-filter --msg-filter "sed s/change/changed/" HEAD'),
    ('force option', '-f --msg-filter "sed s/change/changed/" HEAD'),
    ('state branch', '--state-branch saved --msg-filter "sed s/change/changed/" HEAD'),
    ('unknown option', '--made-up HEAD'),
    ('unknown option prefix', '--msg-fi cat HEAD'),
)


SUBTREE_HAND = (
    ('help', '-h'),
    ('require prefix', 'split'),
    ('empty prefix', 'split --prefix='),
    ('add a source commit', 'add --prefix=other side'),
    ('add with a separate squash commit', 'add --prefix=other --squash side'),
    ('add from a local remote', 'add --prefix=other . side'),
    ('add with an explicit message', 'add -Pother -m "manual add" side'),
    ('reject an existing prefix', 'add --prefix=lib side'),
    ('merge a source revision', 'merge --prefix=lib side'),
    ('merge with a custom message', 'merge --prefix=lib -m "manual merge" side'),
    ('merge using an existing squash', 'merge --prefix=lib --squash side'),
    ('pull from a local remote', 'pull --prefix=lib . side'),
    ('push to a local remote', 'push --prefix=lib ./up.git refs/heads/rewrite'),
    ('split the current history', 'split --prefix=lib'),
    ('split a historical revision', 'split --prefix=lib HEAD~1'),
    ('split a missing prefix', 'split --prefix=absent'),
    ('split a missing revision', 'split --prefix=lib no-rev'),
    ('quiet split', 'split --prefix=lib --quiet'),
    ('debug split', 'split --prefix=lib --debug'),
    ('annotated split', 'split --prefix=lib "--annotate=lib "'),
    ('publish a split branch', 'split --prefix=lib --branch=split-out'),
    ('join the split tree back', 'split --prefix=lib --rejoin'),
    ('ignore earlier joins', 'split --prefix=lib --ignore-joins'),
    ('anchor a split', 'split --prefix=lib --onto=side'),
    ('invalid branch option for merge', 'merge --prefix=lib --branch=out side'),
    ('missing merge operand', 'merge --prefix=lib'),
    ('unknown option', 'split --prefix=lib --made-up'),
    ('unknown option prefix', 'split --pre=lib'),
)


def hand_history(git, ngit, keep, verb, cases):
    import re
    import shlex

    root = os.path.abspath(f'{verb}-hand')
    os.mkdir(root)
    repo = os.path.join(root, 'r')
    saved = os.path.join(root, 'initial')
    home = os.path.join(root, 'home')
    temp = os.path.join(root, 'tmp')
    os.mkdir(repo)
    os.mkdir(home)
    os.mkdir(temp)
    env = dict(os.environ, HOME=home, TMPDIR=temp,
               GIT_CONFIG_GLOBAL=os.devnull, GIT_CONFIG_NOSYSTEM='1', LC_ALL='C',
               GIT_OPTIONAL_LOCKS='0', GIT_ALLOW_PROTOCOL='file',
               GIT_AUTHOR_NAME='A', GIT_AUTHOR_EMAIL='a@example.com',
               GIT_COMMITTER_NAME='C', GIT_COMMITTER_EMAIL='c@example.com',
               GIT_AUTHOR_DATE='1700000000 +0900', GIT_COMMITTER_DATE='1700000000 +0900',
               FILTER_BRANCH_SQUELCH_WARNING='1')

    def command(*args):
        return subprocess.run([git, *args], cwd=repo, env=env, capture_output=True, check=True).stdout

    command('init', '-q', '-b', 'main')
    command('config', 'maintenance.auto', 'false')
    os.mkdir(os.path.join(repo, 'd'))
    for tick in range(1, 4):
        for name in ('a', 'b c', 'd/file', 'd/café'):
            with open(os.path.join(repo, name), 'w', encoding='utf-8') as stream:
                stream.write(f'{tick} {name}\n')
        command('add', '--', '.')
        command('commit', '-qm', f'change {tick}')
    command('tag', '-am', 'annotated', 'marked', 'HEAD~1')
    if verb == 'subtree':
        command('branch', 'side', 'HEAD~1')
        command('subtree', 'add', '-q', '--prefix=lib', 'side~1')
        with open(os.path.join(repo, 'lib', 'a'), 'a', encoding='utf-8') as stream:
            stream.write('subtree edit\n')
        command('add', '--', 'lib')
        command('commit', '-qm', 'edit subtree')
        command('init', '--bare', '-q', 'up.git')
        with open(os.path.join(repo, '.git', 'info', 'exclude'), 'a') as stream:
            stream.write('up.git/\n')
    shutil.copytree(repo, saved, symlinks=True)

    def normalize(value):
        value = re.sub(rb'Rewrite [0-9a-f]+ \(\d+/\d+\) *'
                       rb'\(\d+ seconds passed, remaining \d+ predicted\)', b'', value)
        return re.sub(rb'[^\n\r]*\r', b'', value.replace(repo.encode(), b'<repo>'))

    differences = 0
    for number, (description, options) in enumerate(cases, 1):
        args = [verb, *shlex.split(options)]
        result = []
        for executable in (git, ngit):
            shutil.rmtree(repo)
            shutil.copytree(saved, repo, symlinks=True)
            if verb == 'subtree':
                command('update-index', '-q', '--refresh')
            p = subprocess.run([executable, *args], cwd=repo, env=env, input=b'',
                               capture_output=True, timeout=60)
            state = {key: value for key, value in snapshot(repo).items()
                     if not any(key.startswith(f'.git/{name}/') for name in ('objects', 'logs'))}
            state[os.path.join('.git', 'index')] = command('ls-files', '--stage', '-z')
            state['objects'] = command('cat-file', '--batch-all-objects', '--batch-check')
            state['refs'] = command('for-each-ref')
            result.append((p.returncode, normalize(p.stdout), normalize(p.stderr), state))
        want, got = result
        if want != got:
            differences += 1
            print(f'hand case {number}, {description}: {args!r}')
            print(f'  git {want[:3]!r}\n  ngit {got[:3]!r}')
            changed = sorted(k for k in want[3].keys() | got[3].keys()
                             if want[3].get(k) != got[3].get(k))
            if changed:
                print(f'  repository files differ {changed!r}')
            if keep:
                shutil.copytree(repo, os.path.join(root, f'failure-{number}'), symlinks=True)
    print(f'{len(cases)} {verb} hand cases, {differences} differences')
    if keep:
        print(f'kept {root}')
    else:
        shutil.rmtree(root)
    return int(differences != 0)


def worker(argv):
    import argparse
    parser = argparse.ArgumentParser()
    parser.add_argument("ngit")
    parser.add_argument("--seeds", default="1")
    parser.add_argument("--seconds", type=float, default=0)
    parser.add_argument("--keep", action="store_true")
    parser.add_argument("--hand", nargs="?", const="difftool", choices=("difftool", "mergetool", "filter-branch", "subtree"))
    parser.add_argument("--worker", action="store_true")
    args = parser.parse_args(argv)
    ngit = os.path.abspath(args.ngit)
    git = shutil.which("git")
    if not git:
        print("git not found in PATH", file=sys.stderr)
        return 2
    if args.hand == "difftool":
        return hand_difftool(git, ngit, args.keep)
    if args.hand == "mergetool":
        return hand_mergetool(git, ngit, args.keep)
    if args.hand == "filter-branch":
        return hand_history(git, ngit, args.keep, args.hand, FILTER_BRANCH_HAND)
    if args.hand == "subtree":
        return hand_history(git, ngit, args.keep, args.hand, SUBTREE_HAND)
    seeds = []
    for part in args.seeds.split(","):
        lo, sep, hi = part.partition("-")
        seeds.extend(range(int(lo), int(hi if sep else lo) + 1))
    start = time.monotonic()
    count = failures = 0
    seed_index = 0
    while seed_index < len(seeds) or (args.seconds and time.monotonic() - start < args.seconds):
        if args.seconds and time.monotonic() - start >= args.seconds:
            break
        seed = seeds[seed_index] if seed_index < len(seeds) else seeds[-1] + seed_index - len(seeds) + 1
        root = os.getcwd()
        home = os.path.join(root, "home-%d" % seed)
        os.mkdir(home)
        case_root = os.path.join(root, "seed-%d" % seed)
        os.mkdir(case_root)
        bad = one_case(seed, 0, ngit, case_root, home)
        if bad:
            failures += 1
            print("seed %d case 0: %r" % (seed, bad))
            if not args.keep:
                shutil.rmtree(case_root)
            else:
                print("kept", case_root)
        else:
            shutil.rmtree(case_root)
        shutil.rmtree(home)
        count += 1
        seed_index += 1
        sys.stdout.flush()
        if not args.seconds and seed_index >= len(seeds):
            break
    print("%d seeds, %d cases, %d differences" % (count, count, failures))
    return 1 if failures or not count else 0


def main():
    if "--worker" not in sys.argv:
        command = ['cd "$(mktemp -d)" || exit 1; exec python3 "$0" "$@"',
                   os.path.abspath(__file__), *sys.argv[1:], "--worker"]
        return subprocess.call(["bash", "-c", *command])
    return worker(sys.argv[1:])


if __name__ == "__main__":
    sys.exit(main())
