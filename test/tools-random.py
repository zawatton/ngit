#!/usr/bin/env python3
"""Compare ngit's tool commands with Git on random cases."""
import os
import random
import signal
import socket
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
    shutil.copytree(template, gitdir)
    shutil.copytree(template, ngitdir)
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
    ('select a remote gitlink', '--tool=take -y module', b'r\n'),
    ('keep a file relocated by a directory collision', '--tool=take -y collision~HEAD', b'c\n'),
    ('remove a file relocated by a directory collision', '--tool=take -y collision~HEAD', b'd\n'),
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


MERGETOOL_EXTRA_HAND = (
    ('use a separate tool argument', '--tool take -y a', b''),
    ('missing long tool argument', '--tool', b''),
    ('missing order argument', '-y --tool=take a -O', b''),
    ('unsupported long order option', '--order-file=order', b''),
)


MERGE_STANDINS = {
    "araxis": "compare", "bc": "bcompare", "bc3": "bcompare", "bc4": "bcompare",
    "codecompare": "CodeMerge", "deltawalker": "DeltaWalker",
    "diffmerge": "diffmerge", "diffuse": "diffuse", "ecmerge": "ecmerge",
    "emerge": "emacs", "examdiff": "ExamDiff.com", "guiffy": "guiffy",
    "gvimdiff": "gvim", "gvimdiff1": "gvim", "gvimdiff2": "gvim", "gvimdiff3": "gvim",
    "kdiff3": "kdiff3", "meld": "meld",
    "nvimdiff": "nvim", "nvimdiff1": "nvim", "nvimdiff2": "nvim", "nvimdiff3": "nvim",
    "opendiff": "opendiff", "p4merge": "p4merge", "smerge": "smerge", "tkdiff": "tkdiff",
    "tortoisemerge": "tortoisemerge",
    "vimdiff": "vim", "vimdiff1": "vim", "vimdiff2": "vim", "vimdiff3": "vim",
    "vscode": "code", "winmerge": "WinMergeU.exe", "xxdiff": "xxdiff",
}


def hand_mergetool(git, ngit, keep, cases=MERGETOOL_HAND, seed=0, builtins=False,
                   mode_checks=False):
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

    if builtins:
        tools = os.path.join(root, "tools")
        os.mkdir(tools)
        for program in sorted(set(MERGE_STANDINS.values())):
            path = os.path.join(tools, program)
            with open(path, "w", encoding="utf-8") as stream:
                stream.write('#!/bin/sh\nprintf "%s\\0" "${0##*/}" "$@" >>"$NGIT_TEST_TOOL_LOG"\n')
            os.chmod(path, 0o755)
        env["PATH"] = tools + os.pathsep + env["PATH"]
        env["DISPLAY"] = ":test"
        env["NGIT_TEST_TOOL_LOG"] = os.path.join(root, "tool-argv")
        cases = (("list built-ins", "--tool-help", b""),) + tuple(
            (name, f"--tool={name} -y a", b"y\ny\n") for name in MERGE_STANDINS
        )

    masks = {}
    if mode_checks:
        cases = []
        cfg = '-c mergetool.check.trustExitCode=true + '
        for mask in (0o002, 0o022, 0o077):
            for outcome in ("failed", "successful", "deleted", "hidden", "deleted hidden"):
                description = f"{outcome} tool under umask {mask:03o}"
                name = "del" if outcome.startswith("deleted") else "a"
                exit_code = "1" if outcome in ("failed", "hidden") else "0"
                extra_config = "-c mergetool.check.hideResolved=true " if "hidden" in outcome else ""
                masks[description] = (mask, exit_code)
                cases.append((description, f"{extra_config}{cfg}--tool=check -y {name}", b""))

    def command(*args, check=True):
        return subprocess.run([git, *args], cwd=repo, env=env, capture_output=True, check=check)

    def write(name, data):
        with open(os.path.join(repo, name), 'w', encoding='utf-8') as stream:
            stream.write(data)
            if seed and name != 'order':
                stream.write(f'context {seed}\n')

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
        text = 'deleted conflict\noriginal content\nindependent file\n' if name == 'del' else 'common\nancestor\nend\n'
        write(name, text)
    if mode_checks:
        os.chmod(os.path.join(repo, "a"), 0o775)
    command('add', '--', '.')
    command('commit', '-qm', 'ancestor')
    command('branch', 'other')
    for branch in ('main', 'other'):
        command('checkout', '-q', branch)
        for name in (*files, 'both'):
            if name == 'del' and branch == 'main':
                write(name, 'deleted conflict\nmain edit\nindependent file\n')
            elif name != 'del':
                write(name, f'common\n{branch}\nend\n')
        if branch == 'other':
            os.unlink(os.path.join(repo, 'del'))
            os.mkdir(os.path.join(repo, 'collision'))
            write('collision/sub', 'side directory\n')
        else:
            write('collision', 'main file\n')
        os.symlink('a' if branch == 'main' else 'b c', os.path.join(repo, 'link'))
        command('add', '--', '.')
        command('commit', '-qm', branch)
    command('checkout', '-q', 'main')
    merge = command('merge', '--no-edit', 'other', check=False)
    if merge.returncode != 1:
        raise RuntimeError(merge)
    gitlinks = b''.join(b'160000 %s %d\tmodule\n' % (command('rev-parse', ref).stdout.strip(), stage)
                       for stage, ref in enumerate(('HEAD~1', 'HEAD', 'other'), 1))
    subprocess.run([git, 'update-index', '--index-info'], cwd=repo, env=env,
                   input=gitlinks, capture_output=True, check=True)
    shutil.copytree(repo, saved, symlinks=True)

    def normalize(value):
        return re.sub(rb'(_(?:BASE|LOCAL|REMOTE|BACKUP)_)\d+',
                      rb'\1N', value)

    differences = 0
    for n, (description, options, answers) in enumerate(cases, 1):
        mask, exit_code = masks.get(description, (-1, None))
        cfg, separator, opts = options.partition(' + ')
        args = [*shlex.split(cfg), 'mergetool', *shlex.split(opts)] if separator else [
            'mergetool', *shlex.split(cfg)]
        result = []
        for executable in (git, ngit):
            shutil.rmtree(repo)
            shutil.copytree(saved, repo, symlinks=True)
            if builtins:
                with open(env["NGIT_TEST_TOOL_LOG"], "wb"):
                    pass
            command_args = args
            if mode_checks:
                os.chmod(os.path.join(repo, "a"), 0o775)
                os.chmod(os.path.join(repo, "del"), 0o666 & ~mask)
                command_args = ["-c", 'mergetool.check.cmd=stat -c "%a" "$MERGED" '
                                '"$BACKUP" "$LOCAL" "$BASE" "$REMOTE"; exit ' + exit_code, *args]
            p = subprocess.run([executable, *command_args], cwd=repo, env=env, umask=mask,
                               input=answers, capture_output=True, timeout=30)
            state = {os.fsdecode(normalize(os.fsencode(k))): v for k, v in snapshot(repo).items()}
            if builtins:
                with open(env["NGIT_TEST_TOOL_LOG"], "rb") as stream:
                    state["tool argv"] = normalize(stream.read())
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
                if builtins:
                    for name in ("a", "tool argv"):
                        if name in changed:
                            print(f'  {name}: git {want[3].get(name)!r}, ngit {got[3].get(name)!r}')
            if keep:
                shutil.copytree(repo, os.path.join(root, f'failure-{n}'), symlinks=True)
    print(f'{len(cases)} mergetool hand cases, {differences} differences')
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
    ('reuse a saved state branch', '-f --state-branch refs/heads/filter-state --msg-filter "sed s/change/edited/" prior'),
    ('unknown option', '--made-up HEAD'),
    ('unknown option prefix', '--msg-fi cat HEAD'),
)


FILTER_BRANCH_EXTRA_HAND = (
    ('missing subdirectory filter operand', '--subdirectory-filter'),
    ('missing state branch operand', '--state-branch'),
    ('missing temporary directory operand', '-d'),
    ('missing backup namespace operand', '--original'),
    ('missing env filter operand', '--env-filter'),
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
    ('split a file instead of a directory', 'split --prefix=a'),
    ('split at the end of options', 'split --prefix=lib -- HEAD'),
    ('a second revision after the selected revision', 'split --prefix=lib HEAD HEAD~1'),
    ('add with a signing key', 'add --prefix=other --gpg-sign=TESTKEY side'),
    ('split with a signing key', 'split --prefix=lib --gpg-sign=TESTKEY'),
    ('invalid branch option for merge', 'merge --prefix=lib --branch=out side'),
    ('missing merge operand', 'merge --prefix=lib'),
    ('unknown option', 'split --prefix=lib --made-up'),
    ('unique option prefix', 'split --pre=lib'),
)

SUBTREE_EXTENDED_HAND = (
    ('ambiguous option prefix', 'split --no- --prefix=lib'),
    ('cancel an explicit prefix', 'split --prefix=lib --no-prefix'),
    ('cancel an annotation', 'split --prefix=lib --annotate=X --no-annotate'),
    ('cancel an ancestry anchor', 'split --prefix=lib --onto=side --no-onto'),
    ('split after a squashed add', 'split --prefix=squashed --quiet'),
    ('split after a previous rejoin', 'split --prefix=lib --quiet'),
)


def write_signer(signer):
    with open(signer, 'w', encoding='utf-8') as stream:
        stream.write(
            "#!/bin/sh\ncat >/dev/null\n"
            "printf '%s\\n' '-----BEGIN PGP SIGNATURE-----' "
            "'fixed-signature' '-----END PGP SIGNATURE-----'\n"
            "printf '%s\\n' '[GNUPG:] SIG_CREATED D 1 10 00 1700000000 TESTKEY' >&2\n"
        )
    os.chmod(signer, 0o755)


def hand_history(git, ngit, keep, verb, cases, seed=0):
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
                if seed:
                    stream.write(f'context {seed * tick}\n')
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
        signer = os.path.join(root, 'signer')
        write_signer(signer)
        command('config', 'gpg.program', signer)
        with open(os.path.join(repo, '.git', 'info', 'exclude'), 'a') as stream:
            stream.write('up.git/\n')
    shutil.copytree(repo, saved, symlinks=True)

    def normalize(value):
        value = re.sub(rb'(subtree-cache/)\d+', rb'\1PID', value)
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
            if description == 'split after a squashed add':
                command('subtree', 'add', '-q', '--squash', '--prefix=squashed', 'side~1')
                with open(os.path.join(repo, 'squashed', 'a'), 'a', encoding='utf-8') as stream:
                    stream.write('edited after the squash\n')
                command('add', '--', 'squashed/a')
                command('commit', '-qm', 'edit after squash')
            if description == 'split after a previous rejoin':
                command('subtree', 'split', '-q', '--rejoin', '--prefix=lib')
            if description == 'reuse a saved state branch':
                command('branch', 'prior')
                command('filter-branch', '--state-branch', 'refs/heads/filter-state',
                        '--msg-filter', 'sed s/change/edited/', 'main')
            p = subprocess.run([executable, *args], cwd=repo, env=env, input=b'',
                               capture_output=True, timeout=60)
            state = {key: value for key, value in snapshot(repo).items()
                     if not any(key == f'.git/{name}' or key.startswith(f'.git/{name}/')
                                for name in ('objects', 'logs', 'subtree-cache'))}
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


INSTAWEB_HAND = (
    ('default install configuration', '--httpd=lighttpd start'),
    ('bind to localhost', '--local --httpd=lighttpd --port=8125 start'),
    ('short port and daemon options', '-p 8126 -d lighttpd --start'),
    ('configured server and port', 'start'),
    ('stop without a running daemon', '--stop'),
    ('restart without a running daemon', '--restart'),
    ('start, stop and restart in sequence', 'start | stop | restart'),
    ('HTTP daemon with explicit flags', '--httpd="lighttpd -f" --port=8127 start'),
    ('browser invocation', '--browser=firefox --port=8128'),
    ('Apache module path', '--httpd=apache2 --module-path=missing --local start'),
    ('Mongoose configuration', '--httpd=mongoose --port=8129 start'),
    ('an unrecognized daemon', '--httpd=nginx start'),
    ('a daemon missing from PATH', '--httpd=missing-daemon start'),
    ('unknown option', '--no-such'),
    ('unsupported option prefix', '--por=8127 start'),
    ('help', '-h'),
)


INSTAWEB_BACKENDS_HAND = (
    ('Python daemon', '--httpd=python --local --port=8131 start'),
    ('WEBrick daemon', '--httpd=webrick --local --port=8132 start'),
    ('Plack daemon', '--httpd=plackup --local --port=8133 start'),
)


def hand_instaweb_python(git, ngit):
    import http.client

    root = os.path.abspath("instaweb-python")
    os.mkdir(root)
    home = os.path.join(root, "home")
    tools = os.path.join(root, "bin")
    repo = os.path.join(root, "repo")
    template = os.path.join(root, "template")
    os.mkdir(home)
    os.mkdir(tools)
    os.mkdir(template)
    os.symlink(sys.executable, os.path.join(tools, "python"))
    env = dict(os.environ, HOME=home, GIT_CONFIG_GLOBAL=os.devnull,
               GIT_CONFIG_NOSYSTEM="1", GIT_ALLOW_PROTOCOL="file",
               PATH=tools + os.pathsep + os.environ["PATH"])
    subprocess.run([git, "init", "-q"], cwd=template, env=env, check=True)
    paths = ("/", "/?p=missing", "/gitweb.cgi?p=missing",
             "/cgi-bin/gitweb.cgi", "/missing", "/static/")

    def launch(executable):
        shutil.copytree(template, repo)
        with socket.socket() as reserve:
            reserve.bind(("127.0.0.1", 0))
            port = reserve.getsockname()[1]
        command = [executable, "instaweb", "--httpd=python", "--local", f"--port={port}"]
        with open(os.path.join(root, "server.log"), "w+b") as log:
            def action(flag):
                return subprocess.run(command + [flag], cwd=repo, env=env,
                                      stdout=log, stderr=log, timeout=15).returncode

            def request(path):
                connection = http.client.HTTPConnection("127.0.0.1", port, timeout=2)
                try:
                    connection.request("GET", path)
                    response = connection.getresponse()
                    response.read()
                    return response.status, response.getheader("Location")
                finally:
                    connection.close()

            started = action("--start")
            try:
                deadline = time.monotonic() + 5
                while True:
                    try:
                        first = request(paths[0])
                        break
                    except OSError:
                        if time.monotonic() >= deadline:
                            log.seek(0)
                            raise RuntimeError(log.read().decode(errors="replace"))
                        time.sleep(0.05)
                responses = [first, *(request(path) for path in paths[1:])]
            finally:
                stopped = action("--stop")
                shutil.rmtree(repo)
            return started, responses, stopped

    expected = launch(git)
    actual = launch(ngit)
    differences = sum(a != b for a, b in zip(expected[1], actual[1]))
    differences += int(expected[0] != actual[0]) + int(expected[2] != actual[2])
    if differences:
        print(f"instaweb Python, GET {paths!r}\n  git {expected!r}\n  ngit {actual!r}")
    print(f"{len(paths) + 2} instaweb Python comparisons, {differences} differences")
    return int(bool(differences))


def hand_instaweb(git, ngit, keep, cases=INSTAWEB_HAND, seed=0):
    import shlex

    root = os.path.abspath('instaweb-hand')
    repo = os.path.join(root, 'r')
    saved = os.path.join(root, 'initial')
    home = os.path.join(root, 'home')
    tools = os.path.join(root, 'path')
    assets = os.path.join(root, 'assets')
    for path in (repo, home, tools, assets):
        os.makedirs(path)
    # The browser is a stand-in. Its readiness check uses a loopback server.
    script = ('#!/bin/sh\nprintf "%s:" "${0##*/}" >>"$WEB_CAPTURE"\n'
              'printf " [%s]" "$@" >>"$WEB_CAPTURE"\nprintf "\\n" >>"$WEB_CAPTURE"\n')
    server = os.path.join(tools, 'ready.py')
    with open(server, 'w') as stream:
        stream.write("""import http.server
import os
import sys
import time
class Ready(http.server.BaseHTTPRequestHandler):
    def do_GET(self):
        self.send_response(200)
        self.end_headers()
        self.wfile.write(b'ready')
    do_HEAD = do_GET
server = http.server.HTTPServer(('127.0.0.1', int(sys.argv[1])), Ready)
server.timeout = .2
for path in sys.argv[2:]:
    with open(path, 'w') as stream:
        stream.write(str(os.getpid()) + '\\n')
until = time.monotonic() + 8
while time.monotonic() < until:
    server.handle_request()
""")
    for name in ('lighttpd', 'apache2', 'mongoose', 'nginx', 'firefox',
                 'python', 'python3', 'webrick', 'ruby', 'plackup'):
        path = os.path.join(tools, name)
        with open(path, 'w') as stream:
            if name == 'firefox':
                stream.write('#!/bin/sh\n'
                             'case "$1" in -version|--version) echo "Mozilla Firefox 128.0"; exit;; esac\n')
                stream.write(script[10:])
            else:
                stream.write(script)
            if name == 'lighttpd':
                stream.write(r'''if test "$WEB_LIVE" = 1; then
    for conf do :; done
    pidfile=$(sed -n 's/^server.pid-file = "\(.*\)"$/\1/p' "$conf")
    port=$(sed -n 's/^server.port = //p' "$conf")
    "$WEB_PYTHON" "$WEB_SERVER" "$port" "$pidfile" "$WEB_SERVER_PID" </dev/null >/dev/null 2>&1 &
fi
''')
        os.chmod(path, 0o755)
    with open(os.path.join(assets, 'gitweb.cgi'), 'w') as stream:
        stream.write('#!/bin/sh\n')
    capture = os.path.join(root, 'capture')
    env = dict(os.environ, HOME=home, PATH=tools + os.pathsep + os.environ['PATH'],
               GIT_CONFIG_GLOBAL=os.devnull, GIT_CONFIG_NOSYSTEM='1', LC_ALL='C',
               GIT_ALLOW_PROTOCOL='file', GITWEBDIR=assets, WEB_CAPTURE=capture,
               WEB_PYTHON=sys.executable, WEB_SERVER=server, WEB_SERVER_PID=os.path.join(root, 'server-pid'))
    for args in (('init', '-q', '-b', 'main'), ('config', 'instaweb.httpd', 'lighttpd'),
                 ('config', 'instaweb.port', str(8130 + seed % 10)), ('config', 'instaweb.local', 'true'),
                 ('config', 'browser.firefox.path', os.path.join(tools, 'firefox'))):
        subprocess.run([git, *args], cwd=repo, env=env, capture_output=True, check=True)
    shutil.copytree(repo, saved)
    differences = 0
    for number, (description, options) in enumerate(cases, 1):
        result = []
        commands = [['instaweb', *shlex.split(command)] for command in options.split(' | ')]
        if '--browser=firefox' in commands[0]:
            with socket.socket() as sock:
                sock.bind(('127.0.0.1', 0))
                port = sock.getsockname()[1]
            commands[0] = [f'--port={port}' if word.startswith('--port=') else word
                           for word in commands[0]]
        for executable in (git, ngit):
            shutil.rmtree(repo)
            shutil.copytree(saved, repo)
            with open(capture, 'wb'):
                pass
            records = []
            for args in commands:
                import re

                live = '--browser=firefox' in args
                case_env = dict(env, WEB_LIVE='1' if live else '0')
                try:
                    p = subprocess.run([executable, *args], cwd=repo, env=case_env, input=b'',
                                       capture_output=True, timeout=20)
                    stdout = re.sub(rb"(Waiting for '[^']+' to start )\.+", rb'\1.', p.stdout)
                    records.append((p.returncode, stdout, p.stderr))
                except subprocess.TimeoutExpired as error:
                    records.append(('timeout', error.stdout, error.stderr))
                finally:
                    marker = case_env['WEB_SERVER_PID']
                    if live and os.path.exists(marker):
                        try:
                            with open(marker) as stream:
                                pid = int(stream.read())
                            with open(f'/proc/{pid}/cmdline', 'rb') as stream:
                                if os.fsencode(server) in stream.read().split(b'\0'):
                                    os.kill(pid, signal.SIGTERM)
                        except (ProcessLookupError, FileNotFoundError):
                            pass
                        os.unlink(marker)
            with open(capture, 'rb') as stream:
                log = stream.read()
            files = snapshot(repo)
            pid = os.path.join('.git', 'pid')
            if pid in files:
                files[pid] = ('pid',)
            result.append((records, log, files))
        want, got = result
        if want != got:
            differences += 1
            print(f'hand case {number}, {description}: {commands!r}')
            print(f'  git {want[:2]!r}\n  ngit {got[:2]!r}')
            changed = sorted(k for k in want[2].keys() | got[2].keys()
                             if want[2].get(k) != got[2].get(k))
            if changed:
                print(f'  repository files differ {changed!r}')
            if keep:
                shutil.copytree(repo, os.path.join(root, f'failure-{number}'))
    print(f'{len(cases)} instaweb hand cases, {differences} differences')
    if keep:
        print(f'kept {root}')
    else:
        shutil.rmtree(root)
    return int(differences != 0)


def hand_subtree_signing(git, ngit, keep):
    root = os.path.abspath("subtree-signing")
    os.mkdir(root)
    home = os.path.join(root, "home")
    repo = os.path.join(root, "r")
    expected_repo = os.path.join(root, "expected")
    os.mkdir(home)
    os.mkdir(repo)
    env = dict(os.environ, HOME=home, GIT_CONFIG_GLOBAL=os.devnull,
               GIT_CONFIG_NOSYSTEM="1", GIT_ALLOW_PROTOCOL="file",
               GIT_AUTHOR_NAME="A", GIT_AUTHOR_EMAIL="a@example.com",
               GIT_COMMITTER_NAME="C", GIT_COMMITTER_EMAIL="c@example.com",
               GIT_AUTHOR_DATE="1700000000 +0000", GIT_COMMITTER_DATE="1700000000 +0000")
    signer = os.path.join(root, "signer")
    write_signer(signer)

    def command(*args, cwd=repo, data=b""):
        return subprocess.run([git, *args], cwd=cwd, env=env, input=data, capture_output=True,
                              check=True, timeout=30).stdout

    command("init", "-q", "-b", "main")
    command("config", "maintenance.auto", "false")
    command("config", "gpg.program", signer)
    directory = os.path.join(repo, "lib")
    os.mkdir(directory)
    for tick in range(2):
        with open(os.path.join(directory, "input"), "w", encoding="utf-8") as stream:
            stream.write(f"{tick}\n")
        command("add", "lib")
        command("commit", "-qm", f"revision {tick}")
    shutil.copytree(repo, expected_repo, symlinks=True)
    unsigned = command("subtree", "split", "-q", "--prefix=lib", cwd=expected_repo).decode().strip()
    order = command("rev-list", "--reverse", unsigned, cwd=expected_repo).decode().splitlines()
    signed = {}
    for oid in order:
        content = command("cat-file", "commit", oid, cwd=expected_repo)
        headers, message = content.split(b"\n\n", 1)
        items = headers.decode().splitlines()
        args = ["commit-tree", items[0].split()[1], "-STESTKEY", "-F", "-"]
        for item in items:
            if item.startswith("parent "):
                args.extend(("-p", signed[item.split()[1]]))
        signed[oid] = command(*args, cwd=expected_repo, data=message).decode().strip()
    actual = run([ngit, "subtree", "split", "-q", "--prefix=lib", "--gpg-sign=TESTKEY"], repo, env)
    expected = run([git, "rev-parse", signed[unsigned]], expected_repo, env)
    differences = int(actual != expected)
    if differences:
        print(f"subtree signing via Git commit-tree: git {expected!r}, ngit {actual!r}")
        if keep:
            print("kept", root)
    print(f"1 subtree signing case, {differences} differences")
    return differences


REPOSITORY_HAND = (
    ("difftool", "-y", "--extcmd=true", "HEAD~1", "HEAD"),
    ("mergetool", "-y"),
    ("filter-branch", "--msg-filter", "cat", "HEAD"),
    ("subtree", "split", "--quiet", "--prefix=lib"),
    ("instaweb", "--httpd=ngit-missing-server", "--stop"),
)


def hand_repositories(git, ngit, keep):
    root = os.path.abspath("repositories-hand")
    os.mkdir(root)
    home = os.path.join(root, "home")
    os.mkdir(home)
    env = dict(os.environ, HOME=home, GIT_CONFIG_GLOBAL=os.devnull,
               GIT_CONFIG_NOSYSTEM="1", GIT_ALLOW_PROTOCOL="file",
               GIT_AUTHOR_NAME="A", GIT_AUTHOR_EMAIL="a@example.com",
               GIT_COMMITTER_NAME="C", GIT_COMMITTER_EMAIL="c@example.com",
               GIT_AUTHOR_DATE="1700000000 +0000", GIT_COMMITTER_DATE="1700000000 +0000",
               FILTER_BRANCH_SQUELCH_WARNING="1")
    failures = 0
    for kind in ("bare", "linked", "sha256", "subdirectory"):
        case_root = os.path.join(root, kind)
        os.mkdir(case_root)
        repo = os.path.join(case_root, "r")
        actual = repo
        saved = os.path.join(root, "saved")
        options = ("--object-format=sha256",) if kind == "sha256" else ()

        def command(*args, cwd=repo):
            return subprocess.run([git, *args], cwd=cwd, env=env,
                                  capture_output=True, check=True).stdout

        command("init", "-q", "-b", "main", *options, repo, cwd=case_root)
        command("config", "maintenance.auto", "false")
        directory = os.path.join(repo, "lib")
        os.mkdir(directory)
        for tick in range(2):
            with open(os.path.join(directory, "café"), "w", encoding="utf-8") as stream:
                stream.write(f"{tick}\n")
            command("add", "--", "lib")
            command("commit", "-qm", f"revision {tick}")
        if kind == "linked":
            actual = os.path.join(case_root, "worktree")
            command("worktree", "add", "-qb", "linked", actual)
        elif kind == "bare":
            actual = os.path.join(case_root, "bare.git")
            command("clone", "-q", "--bare", repo, actual)
        elif kind == "subdirectory":
            actual = directory
        shutil.copytree(case_root, saved, symlinks=True)
        for args in REPOSITORY_HAND:
            result = []
            for executable in (git, ngit):
                shutil.rmtree(case_root)
                shutil.copytree(saved, case_root, symlinks=True)
                status, out, err = run([executable, *args], actual, env)
                files = {k: v for k, v in snapshot(case_root).items()
                         if "/objects/" not in k and "/logs/" not in k
                         and "subtree-cache" not in k.split(os.sep) and not k.endswith("/index")}
                files["refs"] = command("for-each-ref", cwd=actual)
                files["objects"] = command("cat-file", "--batch-all-objects",
                                          "--batch-check", cwd=actual)
                files["index"] = command("ls-files", "--stage", "-z", cwd=actual)
                result.append((status, out, err, files))
            want, got = result
            if want != got:
                failures += 1
                changed = sorted(k for k in want[3].keys() | got[3].keys()
                                 if want[3].get(k) != got[3].get(k))
                print(f"{kind} hand case: {args!r}\n  git {want[:3]!r}\n  ngit {got[:3]!r}")
                if changed:
                    print(" ", changed[:15])
        shutil.rmtree(saved)
    if keep and failures:
        print("kept", root)
    print(f"{4 * len(REPOSITORY_HAND)} repository cases, {failures} differences")
    return bool(failures)


def random_case(seed, git, ngit, case_root, home, keep):
    """Generate a tool case and execute both clients in equal repositories."""
    import contextlib
    import io

    rng = random.Random(seed)
    verb = ('difftool', 'mergetool', 'subtree', 'filter-branch', 'instaweb')[seed % 5]
    if verb == 'difftool':
        bad = one_case(seed, 0, ngit, case_root, home)
        return (verb, bad) if bad else None
    cwd = os.getcwd()
    report = io.StringIO()
    try:
        os.chdir(case_root)
        with contextlib.redirect_stdout(report):
            if verb == 'mergetool':
                case = rng.choice(MERGETOOL_HAND)
                status = hand_mergetool(git, ngit, keep, (case,), seed)
            elif verb == 'instaweb':
                case = rng.choice(INSTAWEB_HAND)
                status = hand_instaweb(git, ngit, keep, (case,), seed)
            else:
                case = rng.choice(SUBTREE_HAND if verb == 'subtree' else FILTER_BRANCH_HAND)
                status = hand_history(git, ngit, keep, verb, (case,), seed)
    finally:
        os.chdir(cwd)
    return (verb, case, report.getvalue()) if status else None


def worker(argv):
    import argparse
    parser = argparse.ArgumentParser()
    parser.add_argument("ngit")
    parser.add_argument("--seeds", default="1")
    parser.add_argument("--seconds", type=float, default=0)
    parser.add_argument("--keep", action="store_true")
    parser.add_argument("--hand", nargs="?", const="difftool", choices=("difftool", "mergetool", "merge-builtins", "merge-modes", "filter-branch", "subtree", "subtree-signing", "instaweb", "instaweb-backends", "instaweb-python", "repository"))
    parser.add_argument("--worker", action="store_true")
    args = parser.parse_args(argv)
    ngit = os.path.abspath(args.ngit)
    git = shutil.which("git")
    if not git:
        print("git not found in PATH", file=sys.stderr)
        return 2
    if args.hand == "difftool":
        return hand_difftool(git, ngit, args.keep)
    if args.hand in ("mergetool", "merge-builtins", "merge-modes"):
        return hand_mergetool(git, ngit, args.keep, cases=MERGETOOL_HAND + MERGETOOL_EXTRA_HAND,
                              builtins=args.hand == "merge-builtins",
                              mode_checks=args.hand == "merge-modes")
    if args.hand == "filter-branch":
        return hand_history(git, ngit, args.keep, args.hand, FILTER_BRANCH_HAND + FILTER_BRANCH_EXTRA_HAND)
    if args.hand == "subtree":
        return hand_history(git, ngit, args.keep, args.hand, SUBTREE_HAND + SUBTREE_EXTENDED_HAND)
    if args.hand == "subtree-signing":
        return hand_subtree_signing(git, ngit, args.keep)
    if args.hand == "instaweb":
        return hand_instaweb(git, ngit, args.keep)
    if args.hand == "instaweb-python":
        return hand_instaweb_python(git, ngit)
    if args.hand == "instaweb-backends":
        return hand_instaweb(git, ngit, args.keep, INSTAWEB_BACKENDS_HAND)
    if args.hand == "repository":
        return hand_repositories(git, ngit, args.keep)
    seeds = []
    for part in args.seeds.split(","):
        lo, sep, hi = part.partition("-")
        seeds.extend(range(int(lo), int(hi if sep else lo) + 1))
    if not seeds:
        print("0 seeds, 0 cases, 0 differences")
        return 1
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
        try:
            bad = random_case(seed, git, ngit, case_root, home, args.keep)
        except subprocess.TimeoutExpired as error:
            bad = ("timeout", error.cmd, error.timeout)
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
        script = """cd "$(mktemp -d)" || exit 1
scratch=$PWD
python3 "$0" "$@"
status=$?
cd / || exit 1
if [ "$status" -eq 0 ] || [ "$KEEP_TOOLS_TEST" = 0 ]; then
    rm -rf -- "$scratch"
fi
exit "$status"
"""
        command = [script, os.path.abspath(__file__), *sys.argv[1:], "--worker"]
        env = {**os.environ, "KEEP_TOOLS_TEST": str(int("--keep" in sys.argv))}
        return subprocess.call(["bash", "-c", *command], env=env)
    return worker(sys.argv[1:])


if __name__ == "__main__":
    sys.exit(main())
