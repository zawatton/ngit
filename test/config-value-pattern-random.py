#!/usr/bin/env python3
"""Random Git comparisons for config --get value patterns.

Usage: config-value-pattern-random.py NGIT --seeds S[,S2|A-B] --seconds N [--keep]
"""
import argparse, os, random, shutil, subprocess, sys, tempfile, time

ENV = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
           LC_ALL="C", GIT_PAGER="cat", PAGER="cat", HOME=os.path.join(os.getcwd(), "home"))


def run(argv, cwd, env=ENV):
    p = subprocess.run(argv, cwd=cwd, env=env, stdin=subprocess.DEVNULL,
                       capture_output=True, timeout=30)
    return p.returncode, p.stdout, p.stderr


def one_seed(seed, ngit, base, keep, cases):
    rng = random.Random(seed)
    top = tempfile.mkdtemp(prefix="ngit-config-vp-%d-" % seed)
    gitrepo, ngitrepo = os.path.join(top, "git"), os.path.join(top, "ngit")
    env = dict(ENV, HOME=os.path.join(top, "home"))
    os.makedirs(gitrepo)
    os.makedirs(ngitrepo)
    os.makedirs(env["HOME"])
    run(["git", "init", "-q", gitrepo], top, env)
    values = ["alpha", "beta", "a.*", "", "éè", "two words", "alpha"]
    key = rng.choice(["demo.value", "demo.other", "demo.utf8"])
    for value in values:
        run(["git", "-C", gitrepo, "config", "--add", key, value], top, env)
    for scoped, value in [("http.proxy", "generic"),
                          ("http.https://example.com/a.proxy", "path-a"),
                          ("http.https://example.com:8443.proxy", "port")]:
        run(["git", "-C", gitrepo, "config", scoped, value], top, env)
    for color, value in [("demo.color", "bold red"), ("demo.normal", "normal")]:
        run(["git", "-C", gitrepo, "config", color, value], top, env)
    for color, value in [("demo.colorbool", "always"), ("demo.nocolor", "never"),
                         ("demo.autocolor", "auto"), ("demo.badbool", "red bold")]:
        run(["git", "-C", gitrepo, "config", color, value], top, env)
    shutil.copytree(os.path.join(gitrepo, ".git"), os.path.join(ngitrepo, ".git"))
    options = []
    for value in values + ["missing"]:
        options.extend([value, "^" + value + "$", value[:2] + ".*"])
    bad = []
    for case in range(cases):
        pattern = rng.choice(options)
        args = ["config"]
        action = rng.choice(["--get", "--get-all", "--get-regexp", "get-url", "--get-urlmatch",
                             "--get-color", "--get-colorbool", "--list", "set-value",
                             "replace-all", "add-comment", "unset", "unset-all"])
        if action in ("--get", "--get-all", "--get-regexp", "--list") and rng.random() < 0.25:
            args.append("--show-scope")
            if rng.random() < 0.5:
                args.append("--show-origin")
        if action in ("--get", "--get-all") and rng.random() < 0.2:
            args.append("--show-names")
        if action in ("--get", "--get-all", "--get-regexp") and rng.random() < 0.2:
            args.append(rng.choice(["--bool", "--type=bool", "--int", "--type=int",
                                    "--bool-or-int", "--type=bool-or-int",
                                    "--bool-or-str", "--type=bool-or-str",
                                    "--type=color", "--path", "--type=path"]))
        if action == "--get-regexp" and rng.random() < 0.2:
            args.append("--name-only")
        if action in ("--get", "--get-all", "--get-regexp", "--list") and rng.random() < 0.2:
            args.append("-z")
        if action == "--list" and rng.random() < 0.15:
            args.append("--name-only")
        if action in ("--get", "--get-all", "--get-regexp", "set-value",
                      "replace-all", "unset", "unset-all") and rng.random() < 0.5:
            args.append("--fixed-value")
        if action == "set-value":
            args += ["set", "--value", rng.choice(values), key, rng.choice(["replacement", "new-value", "x"]) ]
        elif action == "replace-all":
            args += ["--replace-all", key, rng.choice(["replacement", "new-value", "x"]),
                     rng.choice(options)]
        elif action == "add-comment":
            args += ["--comment", rng.choice(["random comment", "#tag"]), "--add", key,
                     rng.choice(["replacement", "new-value", "x"])]
        elif action == "unset-all":
            args += ["--unset-all", key, rng.choice(options)]
        elif action == "unset":
            args += ["--unset", key, rng.choice(options)]
        elif action == "get-url":
            args += ["get", "--url", rng.choice(["https://example.com/a/b", "https://example.com/x",
                                                  "http://example.com/a"]), key]
        elif action == "--get-urlmatch":
            args += [action, rng.choice(["http.proxy", "http.missing"]),
                     rng.choice(["https://example.com/a/b", "https://example.com/x",
                                 "https://example.com:8443/a", "http://example.com/a", "nope"])]
        elif action == "--get-color":
            args += [action, rng.choice(["demo.color", "demo.normal", "demo.missing"])]
            if rng.random() < 0.5:
                args.append(rng.choice(["blue", "normal"]))
        elif action == "--get-colorbool":
            args += [action, rng.choice(["demo.colorbool", "demo.nocolor", "demo.autocolor",
                                         "demo.missing", "demo.badbool"])]
            if rng.random() < 0.5:
                args.append(rng.choice(["true", "false"]))
        elif action == "--list":
            args.append(action)
        else:
            if action == "--get" and rng.random() < 0.25:
                args += ["--default", rng.choice(["fallback", "", "two words"])]
            if action == "--get-regexp":
                args.append(action)
                key_arg = rng.choice(["demo", ".*", "^" + key + "$", "^nosuch$", "["])
            elif action == "--get-all":
                args.append(action)
                key_arg = key
            else:
                args.append(action)
                key_arg = key
            if rng.random() < 0.03:
                pattern = "["
            if action == "--get-regexp" and rng.random() < 0.3:
                args.append(key_arg)
            else:
                args += [key_arg, pattern]
        want = run(["git"] + args, gitrepo, env)
        got = run([ngit] + args, ngitrepo, env)
        with open(os.path.join(gitrepo, ".git", "config"), "rb") as f:
            git_config = f.read()
        with open(os.path.join(ngitrepo, ".git", "config"), "rb") as f:
            ngit_config = f.read()
        if want != got or git_config != ngit_config:
            bad.append((case, args, want, got, git_config, ngit_config))
    for case, args, want, got, git_config, ngit_config in bad:
        print("seed %d case %d: %r" % (seed, case, args))
        for label, a, b in zip(("status", "stdout", "stderr"), want, got):
            if a != b:
                print("  %s git  %r" % (label, a if label == "status" else a[:300]))
                print("  %s ngit %r" % (label, b if label == "status" else b[:300]))
        if git_config != ngit_config:
            print("  config git  %r" % git_config[-300:])
            print("  config ngit %r" % ngit_config[-300:])
    if bad and keep:
        print("kept", top)
    else:
        shutil.rmtree(top)
    return len(bad)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("ngit")
    ap.add_argument("--seeds", default="1")
    ap.add_argument("--seconds", type=float, default=0)
    ap.add_argument("--cases", type=int, default=20)
    ap.add_argument("--keep", action="store_true")
    a = ap.parse_args()
    seeds = []
    for part in a.seeds.split(","):
        lo, _, hi = part.partition("-")
        seeds.extend(range(int(lo), int(hi or lo) + 1))
    if not seeds or a.cases < 1:
        ap.error("at least one seed and one case are required")
    ngit = os.path.abspath(a.ngit)
    started, failures, count = time.time(), 0, 0
    while count < len(seeds) or a.seconds:
        if a.seconds and time.time() - started >= a.seconds:
            break
        seed = seeds[count] if count < len(seeds) else seeds[-1] + count - len(seeds) + 1
        failures += one_seed(seed, ngit, None, a.keep, a.cases)
        count += 1
    print("%d seeds, %d cases, %d differences" % (count, count * a.cases, failures))
    return 1 if failures or count == 0 else 0


if __name__ == "__main__":
    sys.exit(main())
