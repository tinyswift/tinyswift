#!/usr/bin/env python3
"""Compares the self-hosted checker with the compiler on broken programs.

usage: scripts/selfhost-fuzz.py [SEED [COUNT]]

Changes one token, name or line in programs of the test suite, and prints
those for which the two give different verdicts: the first error, with
its line and column (kept in the directory
that is printed first). Build the compiler first: cargo build --release.
"""
import concurrent.futures
import glob
import os
import random
import re
import subprocess
import sys
import tempfile

root = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
tinyswift = os.path.join(os.environ.get("CARGO_TARGET_DIR", os.path.join(root, "target")), "release/tinyswift")
seed = int(sys.argv[1]) if len(sys.argv) > 1 else 1
count = int(sys.argv[2]) if len(sys.argv) > 2 else 600
random.seed(seed)
work = tempfile.mkdtemp(prefix="selfhost-fuzz-")
print(work)

TOKEN = re.compile(r'//[^\n]*|"(?:\\.|[^"\\\n])*"|\w+|\s+|[-+*/=<>!&|.?]+|.', re.S)
NAME = re.compile(r'[A-Za-z_0-9"]')


def usable(src):
    # The checker's driver has no `#if`; Wasm imports need another target.
    return len(src) < 6000 and "#if" not in src and "@_extern(wasm" not in src and "\n@@@@" not in src


def change_line(src):
    lines = src.split("\n")
    code = [i for i, l in enumerate(lines) if l.strip() and not l.strip().startswith("//")]
    a, b = random.choice(code), random.choice(code)
    how = random.randrange(3)
    if how == 0:
        lines[a] = ""
    elif how == 1:
        lines.insert(b, lines[a])
    else:
        lines[a], lines[b] = lines[b], lines[a]
    return "\n".join(lines)


def change_token(src, names):
    tokens = TOKEN.findall(src)
    code = [i for i, t in enumerate(tokens) if t.strip() and not t.startswith("//")]
    if names:
        code = [i for i in code if NAME.match(tokens[i])]
    if not code:
        return src
    k = random.choice(code)
    old, new = tokens[k], tokens[random.choice(code)]
    if names:
        # A type for a type, a value for a value: most still parse.
        if new[0].isupper() != old[0].isupper():
            return src
        tokens[k] = new
    else:
        tokens[k] = random.choice(["", old + " " + old, new])
    return "".join(tokens)


def verdict(path):
    r = subprocess.run([tinyswift, "check", path], capture_output=True, text=True)
    if r.returncode == 0:
        return "ok"
    m = re.search(r":(\d+:\d+: error: .*)", r.stderr + r.stdout)
    return m.group(1) if m else "crash: " + r.stderr[-200:]


files = []
for d in ("tests/run", "tests/errors", "tests/tasks", "examples"):
    files += sorted(glob.glob(os.path.join(root, d, "*.swift")))
sources = [(f, s) for f in files if usable(s := open(f).read())]
paths, texts = [], []
while len(paths) < count:
    f, src = random.choice(sources)
    how = len(paths) % 3
    new = change_line(src) if how == 0 else change_token(src, how == 1)
    if new == src or not usable(new):
        continue
    path = os.path.join(work, f"{len(paths)}_{os.path.basename(f)}")
    with open(path, "w") as out:
        out.write(new)
    paths.append(path)
    texts.append(new)

checker = os.path.join(work, "checker")
port = [os.path.join(root, "selfhost", f) for f in
        ("lexer.swift", "conditional.swift", "parser.swift", "checker.swift", "library.swift", "json.swift", "checkdump/main.swift")]
subprocess.run([tinyswift, "build", "--backend=cranelift", *port, "-o", checker], check=True)
library = os.path.join(work, "library.txt")
with open(library, "wb") as out:
    subprocess.run([tinyswift, "library-source"], stdout=out, check=True)
got = []
while len(got) < len(texts):
    batch = os.path.join(work, "programs.txt")
    with open(batch, "w") as out:
        out.write("".join(t + "\n@@@@\n" for t in texts[len(got):]))
    r = subprocess.run([checker, library, batch], capture_output=True, text=True)
    lines = r.stdout.splitlines()
    got += lines
    if r.returncode != 0:
        got.append("crash at or after this program: " + r.stderr[-200:].strip())
    elif not lines:
        sys.exit("the checker printed nothing")
with concurrent.futures.ThreadPoolExecutor(os.cpu_count()) as pool:
    want = list(pool.map(verdict, paths))
differ = [(p, g, w) for p, g, w in zip(paths, got, want) if g != w]
for p, g, w in differ:
    print(f"{p}\n   port:     {g}\n   compiler: {w}")
print(f"{len(paths)} programs, {len(differ)} differ")
sys.exit(1 if differ else 0)
