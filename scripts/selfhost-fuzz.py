#!/usr/bin/env python3
"""Compares the self-hosted checker with the compiler on broken programs.

usage: scripts/selfhost-fuzz.py [SEED [COUNT]]

Changes one token, name, line or access modifier in programs of the test
suite, and in programs of several files and modules (tests/access), and
prints those for which the two give different verdicts: the first error as
`--diagnostics=json` shows it, with its place, notes and suggested fixes
(the programs are kept in the directory that is printed first).
Build the compiler first: cargo build --release.
"""
import concurrent.futures
import glob
import json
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
    if not code:
        return src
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


ACCESS = r"(?:(?:private|fileprivate|internal|package|public|open)(?:\(set\))? +)"
DECLARES = re.compile(
    rf"^( *){ACCESS}*(?=(?:(?:static|final|mutating|override|lazy|weak) +)*"
    r"(?:func|var|let|struct|class|actor|enum|init|subscript|typealias|protocol|extension)\b)", re.M)


def change_access(src):
    found = list(DECLARES.finditer(src))
    if not found:
        return src
    m = random.choice(found)
    new = random.choice(["", "private ", "private ", "fileprivate ", "internal ", "public ", "open ",
                         "private(set) ", "public private(set) "])
    return src[:m.start()] + m.group(1) + new + src[m.end():]


def change(src, how):
    if how == 0:
        return change_line(src)
    return change_access(src) if how == 3 else change_token(src, how == 1)


def error(line, names):
    """The JSON error `line` with the names of files, but not where they are."""
    e = json.loads(line)
    for place in [e, *e["fixes"]]:
        name = place.pop("file")
        if names:
            place["file"] = os.path.basename(name)
    return json.dumps(e)


def verdict(command, cwd=None, names=False):
    r = subprocess.run([tinyswift, "check", "--diagnostics=json", *command], capture_output=True, text=True, cwd=cwd)
    if r.returncode == 0:
        return "ok"
    return error(r.stdout, names) if r.stdout.startswith("{") else "crash: " + r.stderr[-200:]


files = []
for d in ("tests/run", "tests/errors", "tests/tasks", "examples"):
    files += sorted(glob.glob(os.path.join(root, d, "*.swift")))
sources = [(f, s) for f in files if usable(s := open(f).read())]
paths, texts = [], []
while len(paths) < count:
    f, src = random.choice(sources)
    new = change(src, len(paths) % 4)
    if new == src or not usable(new):
        continue
    path = os.path.join(work, f"{len(paths)}_{os.path.basename(f)}")
    with open(path, "w") as out:
        out.write(new)
    paths.append(path)
    texts.append(new)


def write(path, text):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w") as out:
        out.write(text)


# Programs of two files: a package and its dependency, or one module.
access = os.path.join(root, "tests/access")
read = lambda name: open(os.path.join(access, name)).read()
pairs = [("Lib.swift", "main.swift"), ("private/store.swift", "private/main.swift")]
uses = {"Lib.swift": "uses.swift", "private/store.swift": "private_uses.swift"}
programs = []
for k in range(count // 4):
    first, second = random.choice(pairs)
    texts2 = [read(first), read(second)]
    if k % 2:
        texts2[1] = random.choice(read(uses[first]).split("// ---\n")[1:])
        if first == "Lib.swift":
            texts2[1] = "import Lib\n" + texts2[1]
    for _ in range(random.randrange(1, 3)):
        i = random.randrange(2)
        texts2[i] = change(texts2[i], random.choice([0, 1, 1, 2, 3, 3, 3, 3]))
    place = os.path.join(work, f"program{k}")
    if first == "Lib.swift":
        write(f"{place}/Lib/tinyswift.toml", '[package]\nname = "Lib"\n')
        write(f"{place}/Lib/Sources/lib.swift", texts2[0])
        write(f"{place}/App/tinyswift.toml",
              '[package]\nname = "App"\n\n[dependencies]\nLib = { path = "../Lib" }\n')
        write(f"{place}/App/Sources/main.swift", texts2[1])
        programs.append((f"{place}/App", [], ["Lib=../Lib/Sources/lib.swift", "App=Sources/main.swift"]))
    else:
        write(f"{place}/store.swift", texts2[0])
        write(f"{place}/main.swift", texts2[1])
        programs.append((place, ["store.swift", "main.swift"], ["store.swift", "main.swift"]))

checker = os.path.join(work, "checker")
port = [os.path.join(root, "selfhost", f) for f in
        ("lexer.swift", "localtypes.swift", "valuegenerics.swift", "nestedprotocols.swift", "classbounds.swift", "captured.swift", "modulenames.swift", "nserrors.swift", "closuretypes.swift", "fallthrough.swift", "observers.swift", "yields.swift", "wrappers.swift", "testing.swift", "rawvalues.swift", "regex.swift", "extras.swift", "regextypes.swift", "protocolstatics.swift", "functionvalues.swift", "collectionvalues.swift", "anycollections.swift", "slots.swift", "pointerarguments.swift", "genericdefaults.swift", "anypatterns.swift", "places.swift", "builders.swift", "unavailable.swift", "packs.swift", "anyvalues.swift", "opaque.swift", "opening.swift", "genericmembers.swift", "metatypes.swift", "memorylayout.swift", "substring.swift", "accumulators.swift", "superclasses.swift", "unneeded.swift", "ordering.swift", "superbounds.swift", "unbound.swift", "staticchoice.swift", "dynamicself.swift", "magic.swift", "literals.swift", "hashing.swift", "debugging.swift", "effects.swift", "callable.swift", "genericbases.swift", "keypaths.swift", "dynamicmembers.swift", "witnesses.swift", "methodvalues.swift", "patternoperators.swift", "mirrors.swift", "subscripts.swift", "operators.swift", "operatorcalls.swift", "overloads.swift", "diagnostics.swift", "conditional.swift", "stringviews.swift", "tokenrules.swift", "parser.swift", "modules.swift", "accesslevels.swift",
         "members.swift", "checker.swift", "throwingguards.swift", "safety.swift", "builtinextensions.swift", "forwarding.swift", "initializers.swift",
         "constraints.swift", "sametypes.swift", "knowntypes.swift", "redeclared.swift", "standins.swift", "implicitunwrap.swift", "nested.swift", "genericrules.swift",
         "escaping.swift", "library.swift", "exports.swift", "codable.swift", "more.swift",
         "checkdump/main.swift")]
subprocess.run([tinyswift, "build", "--backend=cranelift", *port, "-o", checker], check=True)
library = os.path.join(work, "library.txt")
with open(library, "wb") as out:
    subprocess.run([tinyswift, "library-source"], stdout=out, check=True)


def run_port(args, cwd=None):
    # Deeply nested programs need more than the usual 8 MB of stack.
    return subprocess.run(["sh", "-c", 'ulimit -s 65536; exec "$@"', "sh", checker, library, *args],
                          capture_output=True, text=True, cwd=cwd)


def ported(files, cwd=None, names=True):
    r = run_port(["--module", *files], cwd)
    out = r.stdout.strip()
    if r.returncode != 0:
        return "crash: " + r.stderr[-200:].strip()
    return error(out, names) if out.startswith("{") else out


batch = os.path.join(work, "programs.txt")
with open(batch, "w") as out:
    out.write("".join(t + "\n@@@@\n" for t in texts))
r = run_port([batch])
got = [error(line, False) if line.startswith("{") else line for line in r.stdout.splitlines()]
if r.returncode != 0:
    # A crash loses the verdicts not printed yet.
    with concurrent.futures.ThreadPoolExecutor(os.cpu_count()) as pool:
        got = list(pool.map(lambda p: ported([p], names=False), paths))
with concurrent.futures.ThreadPoolExecutor(os.cpu_count()) as pool:
    want = list(pool.map(lambda p: verdict([p]), paths))
with concurrent.futures.ThreadPoolExecutor(os.cpu_count()) as pool:
    for (cwd, files, port_files), g, w in zip(
            programs, pool.map(lambda p: ported(p[2], p[0]), programs),
            pool.map(lambda p: verdict(p[1], p[0], True), programs)):
        paths.append(cwd)
        got.append(g)
        want.append(w)
differ = [(p, g, w) for p, g, w in zip(paths, got, want) if g != w]
for p, g, w in differ:
    print(f"{p}\n   port:     {g}\n   compiler: {w}")
print(f"{len(paths)} programs, {len(differ)} differ")
sys.exit(1 if differ else 0)
