#!/usr/bin/env python3
"""Follows docs/getting-started.md: writes its files, runs its commands and
compares their output, in an empty directory.

    scripts/check-guide.py <guide.md>

`tinyswift` must be on the PATH and its packages in ~/.tinyswift. Comments in
the guide say what each code block is:

    <!-- file: path -->          the file's contents
    <!-- run -->                 commands to run; each must succeed
    <!-- run in the background -->   the same, until the guide ends
    <!-- run if there is X -->   the same, skipped without the program X
    <!-- output -->              what the commands before it printed
"""

import os
import pathlib
import re
import shutil
import signal
import subprocess
import sys
import tempfile
import time
import urllib.error
import urllib.request

guide = pathlib.Path(sys.argv[1]).read_text(encoding="utf-8")
blocks = re.findall(r"^<!-- (.*?) -->\n```\w*\n(.*?)^```$", guide, re.M | re.S)
assert blocks, "no steps found"
# A comment that does not match a block would be a step that nobody checks.
assert len(blocks) == guide.count("<!-- "), "a comment is not followed by a code block"

background: list[subprocess.Popen] = []


def wait_for_server(process: subprocess.Popen) -> None:
    """Waits until the server in the background answers."""
    for _ in range(600):
        if process.poll() is not None:
            sys.exit(f"FAIL: the command in the background ended with {process.returncode}")
        try:
            urllib.request.build_opener(urllib.request.ProxyHandler({})).open("http://localhost:8080/")
            return
        except (urllib.error.URLError, ConnectionError):
            time.sleep(0.1)
    sys.exit("FAIL: nothing answers on port 8080")


def follow(directory: str) -> None:
    where, printed = directory, ""
    env = {**os.environ, "NO_PROXY": "localhost"}
    for what, text in blocks:
        if what.startswith("file: "):
            path = pathlib.Path(where, what.removeprefix("file: "))
            path.write_text(text, encoding="utf-8")
        elif what == "run in the background":
            process = subprocess.Popen(["sh", "-ec", text], cwd=where, env=env, start_new_session=True)
            background.append(process)
            wait_for_server(process)
        elif what == "run" or what.startswith("run if there is "):
            tool = what.removeprefix("run if there is ")
            if what != "run" and not shutil.which(tool):
                print(f"skipped, there is no {tool}: {text.strip()}")
                printed = None
                continue
            print("$ " + text.strip().replace("\n", "\n$ "), flush=True)
            # The commands may change the directory for those after them.
            script = text + '\npwd > "$GUIDE_PWD"\n'
            pwd = pathlib.Path(directory, ".pwd")
            result = subprocess.run(
                ["sh", "-ec", script], cwd=where, env={**env, "GUIDE_PWD": str(pwd)}, stdout=subprocess.PIPE, text=True
            )
            print(result.stdout, end="", flush=True)
            if result.returncode != 0:
                sys.exit(f"FAIL: exit code {result.returncode}")
            where, printed = pwd.read_text().strip(), result.stdout
        elif what == "output":
            if printed is not None and printed != text:
                sys.exit(f"FAIL: the guide says this prints\n{text}")
        else:
            sys.exit(f"FAIL: unknown step '{what}'")


with tempfile.TemporaryDirectory() as directory:
    try:
        follow(os.path.realpath(directory))
    finally:
        for process in background:
            os.killpg(process.pid, signal.SIGTERM)
            process.wait()
print(f"The guide works: {len(blocks)} steps.")
