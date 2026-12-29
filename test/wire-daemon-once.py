#!/usr/bin/env python3
"""Serve two loopback git:// requests through Git's documented inetd mode."""
import os
import socket
import subprocess
import sys

root, port, git, reap, ready_file = (sys.argv[1], int(sys.argv[2]), sys.argv[3],
                                     sys.argv[4], sys.argv[5])
listener = socket.socket()
listener.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
listener.bind(("127.0.0.1", port))
listener.listen(2)
listener.settimeout(30)
with open(ready_file, "w", encoding="ascii") as stream:
    stream.write("ready\n")
for _ in range(2):
    try:
        client, _ = listener.accept()
    except TimeoutError:
        break
    env = dict(os.environ, REMOTE_ADDR="127.0.0.1")
    with client:
        process = subprocess.Popen(
            [sys.executable, reap, git, "daemon", "--inetd", "--export-all",
             "--enable=receive-pack", "--base-path=" + root], stdin=client, stdout=client,
            stderr=subprocess.DEVNULL, cwd=root, env=env)
        process.wait()
listener.close()
