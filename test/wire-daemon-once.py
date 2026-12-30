#!/usr/bin/env python3
"""Serve two loopback git:// requests through Git's documented inetd mode."""
import os
import socket
import subprocess
import sys

root, port, git, ready_file, ngit, export_all, strict = (
    sys.argv[1], int(sys.argv[2]), sys.argv[3], sys.argv[4], sys.argv[5],
    sys.argv[6] == "1", sys.argv[7] == "1")
listener = socket.socket()
listener.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
listener.bind(("127.0.0.1", port))
listener.listen(2)
# Git may retry a connection before the ngit comparison starts.  Keep the
# listener alive for the whole comparison; the harness stops this PID after
# both clients finish.
listener.settimeout(60)
with open(ready_file, "w", encoding="ascii") as stream:
    stream.write("ready\n")
for _index in range(64):
    try:
        client, _ = listener.accept()
    except TimeoutError:
        break
    env = dict(os.environ, REMOTE_ADDR="127.0.0.1")
    with client:
        command = ([ngit] if os.path.exists(ready_file + ".ngit") else [git]) + [
            "daemon", "--inetd", "--verbose"]
        if export_all:
            command.append("--export-all")
        command.extend(["--enable=receive-pack", "--base-path=" + root])
        if strict:
            command.extend(["--strict-paths", os.path.join(root, "repo.git"),
                            os.path.join(root, "ref-remote.git"),
                            os.path.join(root, "ngit-remote.git")])
        if command[0] == ngit:
            env.update(NGIT_CLIENT="0", NGIT_NO_IMAGE="1", NGIT_NO_ELC="1")
        process = subprocess.Popen(command, stdin=client, stdout=client,
                                   stderr=sys.stderr, cwd=root, env=env)
        process.wait()
listener.close()
