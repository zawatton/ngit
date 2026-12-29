#!/usr/bin/env python3
"""Serve two loopback git:// requests through Git's documented inetd mode."""
import os
import socket
import subprocess
import sys

root, port, git, reap, ready_file, ngit = (sys.argv[1], int(sys.argv[2]), sys.argv[3],
                                          sys.argv[4], sys.argv[5], sys.argv[6])
listener = socket.socket()
listener.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
listener.bind(("127.0.0.1", port))
listener.listen(2)
listener.settimeout(30)
with open(ready_file, "w", encoding="ascii") as stream:
    stream.write("ready\n")
for index in range(2):
    try:
        client, _ = listener.accept()
    except TimeoutError:
        break
    env = dict(os.environ, REMOTE_ADDR="127.0.0.1")
    with client:
        if index == 0:
            command = [sys.executable, reap, git, "daemon", "--inetd", "--export-all",
                       "--enable=receive-pack", "--base-path=" + root]
        else:
            command = [sys.executable, reap, ngit, "daemon", "--inetd", "--export-all",
                       "--enable=receive-pack", "--base-path=" + root]
            env.update(NGIT_CLIENT="0", NGIT_NO_IMAGE="1", NGIT_NO_ELC="1")
        process = subprocess.Popen(command, stdin=client, stdout=client,
                                   stderr=sys.stderr, cwd=root, env=env)
        process.wait()
listener.close()
