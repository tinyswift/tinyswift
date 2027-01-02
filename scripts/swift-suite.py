#!/usr/bin/env python3
"""Runs the Swift compiler's own tests against tinyswift.

    git clone --depth 1 --branch swift-6.2-RELEASE https://github.com/swiftlang/swift
    scripts/swift-suite.py swift                 # check against tests/swift-suite
    scripts/swift-suite.py swift --update        # record what passes now
    scripts/swift-suite.py swift --only test/stdlib/Array --show wrong

tinyswift is a subset of Swift, and one unsupported line would rule out a
whole test file, so files are cut into pieces that are tested one by one:

* output:  a program whose output FileCheck compares with its `CHECK` lines.
* unit:    one `suite.test("...") { ... }` closure of a StdlibUnittest test,
           with the declarations it uses and the small replacement for
           StdlibUnittest in tests/swift-suite/StdlibUnittest.swift.
* verify:  one top-level declaration or statement of a `-verify` test with the
           declarations it uses. It has to be rejected on a line with an
           `expected-error`, or accepted if there is none.

Every piece ends up as one of these:

* pass:         tinyswift does what Swift does.
* unsupported:  tinyswift rejects valid code. Safe, but a gap.
* wrong:        tinyswift accepts invalid code, or a program misbehaves.
* crash:        the compiler crashed, hung or produced code that doesn't build.

tests/swift-suite/passing.txt lists the pieces that must keep passing.
tests/swift-suite/known.txt lists the ones that are wrong, with the reason.
Anything else that is wrong or crashes fails the run.
"""

import argparse
import collections
import concurrent.futures
import json
import os
import re
import resource
import shutil
import subprocess
import sys
import tempfile

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
SUITE = os.path.join(REPO, "tests", "swift-suite")

# Directories about parts of Swift that are not a program's behavior
# (compiler internals, other tools) or not on tinyswift's platforms.
SKIPPED_DIRS = re.compile(
    r"/(SDK|Inputs|ClangImporter|Interop|SourceKit|IDE|AutoDiff|Macros|Distributed|"
    r"DebugInfo|SymbolGraph|Index|Driver|ModuleInterface|ScanDependencies|CAS|"
    r"PrintAsObjC|Migrator|api-digester|TBD|SIL|Profiler|refactoring|Backtracing|"
    r"Reflection|RemoteAST|LLVMPasses|Evolution|APINotes)/"
)
# Tests of how the parser goes on after an error, or of other test tools,
# which mean something else when cut into pieces.
SKIPPED_FILES = re.compile(
    r"test/Parse/(conflict_markers|line-directive)\.swift|validation-test/StdlibUnittest/"
)
# Options that change the language, which tinyswift has no equivalent of.
SKIPPED_OPTIONS = re.compile(
    r"-verify-additional-prefix|-enable-(experimental|upcoming)-feature|-swift-version 6"
    r"|-warnings-as-errors|-enable-objc-interop|-import-objc|-module-name|-I |-primary-file"
    r"|-strict-memory-safety|-enable-library-evolution|-package-name|-parse-as-library"
    r"|-concurrency-model|-solver-|-no-allocations"
)
KNOWN_IMPORTS = {
    "Swift", "StdlibUnittest", "StdlibCollectionUnittest", "_Concurrency",
    "SwiftPrivate", "Synchronization",
}
SKIPPED_REQUIREMENTS = re.compile(
    r"REQUIRES:.*\b(objc_interop|OS=(macosx|ios|tvos|watchos|windows)\S*|VENDOR=apple|"
    r"swift_feature_\w+|differentiable_programming|distributed|foundation|"
    r"CPU=(arm64e|i386|armv7)\S*|rdar\S*|PTRSIZE=32|asserts|OS=linux-androideabi)"
)

DECLARES = re.compile(
    r"\b(func|class|struct|enum|protocol|typealias|actor|let|var|precedencegroup|macro)\s+"
    r"(`?\w+`?|(?:[-+*/%<>=!&|^~?.]|[^\w\s\x00-\x7f])+)"
)
MODIFIER = re.compile(
    r"(@\w+(\s*\([^()]*(\([^()]*\)[^()]*)*\))?|public|private|fileprivate|internal|open|package|"
    r"final|indirect|static|class(?=\s+(func|var))|mutating|nonmutating|override|nonisolated|"
    r"isolated|required|convenience|dynamic|lazy|weak|unowned|prefix|postfix|infix)\s*"
)


def mask(src):
    """The source with comments and string contents blanked out (code inside
    interpolations stays), so brackets and identifiers can be found."""
    out = list(src)
    n = len(src)

    def blank(a, b):
        for k in range(a, min(b, n)):
            if out[k] != "\n":
                out[k] = " "

    def code(i, closing):
        depth = 0
        while i < n:
            c = src[i]
            if src.startswith("//", i):
                j = src.find("\n", i)
                j = n if j < 0 else j
                blank(i, j)
                i = j
            elif src.startswith("/*", i):
                level, j = 1, i + 2
                while j < n and level:
                    if src.startswith("/*", j):
                        level, j = level + 1, j + 2
                    elif src.startswith("*/", j):
                        level, j = level - 1, j + 2
                    else:
                        j += 1
                blank(i, j)
                i = j
            elif c == '"' or (c == "#" and re.match(r'#+"', src[i:i + 8])):
                i = string(i)
            elif closing and c == "(":
                depth += 1
                i += 1
            elif closing and c == ")":
                if depth == 0:
                    return i
                depth -= 1
                i += 1
            else:
                i += 1
        return i

    def string(i):
        hashes = 0
        while src[i] == "#":
            hashes, i = hashes + 1, i + 1
        quote = '"""' if src.startswith('"""', i) else '"'
        end, escape = quote + "#" * hashes, "\\" + "#" * hashes
        i += len(quote)
        start = i
        while i < n:
            if src.startswith(end, i):
                blank(start, i)
                return i + len(end)
            if src.startswith(escape, i):
                if src.startswith("(", i + len(escape)):
                    blank(start, i + len(escape))
                    i = code(i + len(escape) + 1, True) + 1
                    start = i
                else:
                    i += len(escape) + 1
            elif src[i] == "\n" and quote == '"':
                blank(start, i)
                return i
            else:
                i += 1
        return i

    code(0, False)
    return "".join(out)


class Chunk:
    """A top-level declaration or statement."""

    def __init__(self, text, code, line):
        self.text, self.code, self.line = text, code, line
        self.end_line = line + text.count("\n")
        flat, depth = [], 0
        for c in code:
            if c in ")]}":
                depth -= 1
            flat.append(c if depth <= 0 else " ")
            if c in "([{":
                depth += 1
        self.head = "".join(flat)
        self.names, self.extends = set(), None
        body = self.head.strip()
        while (m := MODIFIER.match(body)) and m.end():
            body = body[m.end():]
        self.is_import = bool(re.match(r"import\b", body))
        m = re.match(r"extension\s+(?:Swift\.)?(\w+)", body)
        if m:
            self.extends = m[1]
            inherits = body.split("{")[0].split("where")[0].partition(":")
            self.conforms = bool(inherits[1])
            self.adopts = set(re.findall(r"\w+", inherits[2]))
            self.members = {x[1].strip("`") for x in DECLARES.findall(code)}
        elif re.match(r"(prefix |postfix |infix )?operator\b", body):
            self.names.update(re.findall(r"operator\s+(\S+)", body))
        elif body.startswith("#if"):
            self.names.update(x[1].strip("`") for x in DECLARES.findall(code))
        elif m := DECLARES.match(body):
            self.names.add(m[2].strip("`"))
            if m[1] in ("let", "var"):
                self.names.update(re.findall(r",\s*(\w+)\s*[:=]", self.head))
        elif re.match(r"(let|var)\s*\(", body):
            pattern = code[code.index("("):]
            self.names.update(re.findall(r"\w+", pattern[:pattern.find(")")]))
        self.uses = set(re.findall(r"\w+|[-+*/%<>=!&|^~?.]+", code))
        self.uses.update(re.findall(r"(?:[-+*/%<>=!&|^~?.]|[^\w\s\x00-\x7f])+|[^\w\s\x00-\x7f]+", code))
        self.uses.update(re.findall(r"[^\w\s\x00-\x7f]+", code))
        self.is_decl = bool(self.names or self.extends)
        # (`let _ = x` declares nothing that others use.)
        self.names.discard("_")


def chunks(src):
    code = mask(src)
    lines, codes = src.split("\n"), code.split("\n")
    out, start, depth, conditional = [], None, 0, 0

    def flush(end):
        nonlocal start
        if start is not None:
            text, masked = "\n".join(lines[start:end]), "\n".join(codes[start:end])
            if masked.strip():
                out.append(Chunk(text, masked, start + 1))
        start = None

    complete, indent = False, 0
    for i, c in enumerate(codes):
        first = c.strip()
        here = len(c) - len(c.lstrip())
        directive = first.startswith("#if")
        if first and depth == 0 and conditional == 0:
            continues = re.match(r"[.})\]{?:&|,=]|(else|where|catch|while|in)\b|->|[-+*/<>] ", first)
            if start is None or directive or (complete and not continues and here <= indent):
                flush(i)
                start, complete, indent = i, False, here
        if first.startswith("#endif"):
            conditional -= 1
        conditional += directive
        for ch in c:
            if ch in "([{":
                depth += 1
            elif ch in ")]}":
                depth = max(0, depth - 1)
        if start is not None:
            rest = "\n".join(codes[start:i + 1]).strip()
            while (m := MODIFIER.match(rest)) and m.end():
                rest = rest[m.end():]
            complete = bool(rest) and not re.search(r"(=|,|&&|\|\||->|:)\s*$", rest)
    flush(len(lines))
    return out


def needed(roots, pool, everything=False):
    """`roots` and the chunks of `pool` they use, directly or indirectly."""
    by_name = collections.defaultdict(list)
    extensions = [c for c in pool if c.extends]
    for c in pool:
        for name in c.names:
            by_name[name].append(c)
    declared = set(by_name)
    chosen, todo, uses, present = set(map(id, roots)), list(roots), set(), set()
    while todo:
        c = todo.pop()
        uses |= c.uses
        present |= c.names
        for name in c.uses:
            for d in by_name.get(name, ()):
                if id(d) not in chosen:
                    chosen.add(id(d))
                    todo.append(d)
        if not todo:
            for e in extensions:
                if id(e) in chosen:
                    continue
                if e.extends in declared:
                    wanted = e.extends in present and (
                        everything or e.conforms or e.members & uses)
                else:
                    # A built-in type: what it conforms to matters, too.
                    wanted = bool(e.members & uses) or e.extends in uses and bool(e.adopts & present)
                    # An enum's raw type can only be a literal's type through it.
                    if any(n.startswith("ExpressibleBy") for n in e.adopts):
                        raw = re.compile(rf"\benum\s+\w+\s*:\s*{re.escape(e.extends)}\b")
                        wanted = wanted or any(raw.search(d.code) for d in pool if id(d) in chosen)
                if wanted:
                    chosen.add(id(e))
                    todo.append(e)
    return [c for c in pool if id(c) in chosen]


# An empty body of a function or getter that gives a value.
STUB = re.compile(r"^((?!\s*protocol\b).*(?:->(?:==|[^={}\n])*|\bget\s*(?:async\s*)?(?:throws\s*)?))\{\s*\}", re.M)


def run_lines(src):
    text = re.sub(r"\\\n\s*//\s*RUN:", " ", src)
    return re.findall(r"//\s*RUN:\s*(.*)", text)


class Piece:
    def __init__(self, name, kind, source, **more):
        self.name, self.kind, self.source = name, kind, source
        self.__dict__.update(more)


def expected_errors(src):
    """The lines that have an `expected-error`, 1-based."""
    lines = set()
    for i, text in enumerate(src.split("\n"), 1):
        for m in re.finditer(r"expected-error(?:@([-+]\d+)?(?::\d+)?)?\s*(\d+|\*|\d+-\d+|\d\+)?\s*\{\{", text):
            if m[2] not in ("0", "*"):
                lines.add(i + int(m[1] or 0))
    return lines


def unit_tests(top):
    """The `suite.test("name") { body }` chunks, also inside `if #available`."""
    for c in top:
        code = c.code.strip()
        if re.match(r"(if|guard)\s+#available", code) and ".test(" in code:
            opening = c.code.index("{", c.code.index(")"))
            closing = c.code.rindex("}")
            for inner in chunks(c.text[opening + 1:closing]):
                inner.line += c.line - 1 + c.text[:opening].count("\n")
                yield from unit_tests([inner])
        elif re.match(r"\w+\s*\.test\(", code) and code.endswith("}"):
            yield c


def pieces(path, name, shim):
    try:
        src = open(path).read()
    except UnicodeDecodeError:
        return
    # A name for system versions that the options of Swift's test suite define.
    src = re.sub(r"\bSwiftStdlib(?:Target|CurrentOS)? \d+(?:\.\d+)*", "macOS 10.15", src)
    runs = run_lines(src)
    if not runs or SKIPPED_REQUIREMENTS.search(src) or "split-file" in src:
        return
    if re.search(r"-(parse-stdlib|enable-experimental-cxx-interop|import-objc-header|swift-version 4)", src):
        return
    top = chunks(src)
    code = "\n".join(c.code for c in top)
    imports = set(re.findall(r"^\s*(?:@\w+(?:\(\w+\))?[ \t]+)*import[ \t]+(?:(?:struct|class|enum|protocol|func|var|let|typealias)[ \t]+)?(\w+)", code, re.M))
    if imports - KNOWN_IMPORTS:
        return
    body = [c for c in top if not c.is_import]
    joined = "\n".join(runs)
    if "StdlibUnittest" in imports:
        if "%target-" not in joined:
            return
        # The shim is the first part of the pool, so a file's own helpers hide
        # helpers of the same name.
        own = set().union(*[c.names for c in body]) if body else set()
        pool = [c for c in shim if not (c.names & own)] + body
        # (The suites themselves are never needed.)
        decls = [c for c in pool if c.is_decl and not re.search(r"=\s*TestSuite\(", c.code)]
        seen = collections.Counter()
        for c in unit_tests(body):
            opening = first_closure(c)
            title = re.match(r'\s*\w+\s*\.test\(\s*"([^"]*)"', c.text)
            title = re.sub(r"\s+", "_", title[1]) if title else f"line{c.line}"
            seen[title] += 1
            if seen[title] > 1:
                title += f"~{seen[title]}"
            middle = c.code[:opening]
            if opening < 0 or re.search(r"\.(xfail|forEach)\b", middle):
                continue
            block, masked = c.text[opening + 1:c.code.rindex("}")], c.code[opening + 1:c.code.rindex("}")]
            if m := re.match(r"\s*(\([^()]*\)|\w+)?\s*(async\s*)?(throws\s*)?(->\s*\w+\s*)?\bin\b", masked):
                if m[1] and m[1] != "()":
                    continue
                block, masked = block[m.end():], masked[m.end():]
            is_async = re.search(r"\bawait\b", masked)
            test = Chunk(block, masked, c.line)
            test.names, test.extends = set(), None
            used = needed([test], decls + [test])
            text = "\n".join(d.text for d in used if d is not test)
            word, call = ("async ", "await ") if is_async else ("", "")
            # StdlibUnittest starts every test with no objects and looks for leaks.
            before, after = "", ""
            if "LifetimeTracked" in set().union(*[d.names for d in used]):
                before = "LifetimeTracked.instances = 0\n"
                after = 'if LifetimeTracked.instances != 0 { print("@@FAIL leaked objects") }\n'
            text += f"\nfunc _swiftSuiteTest() {word}throws {{{block}\n}}\n{before}"
            text += f'do {{ try {call}_swiftSuiteTest() }} catch {{ print("@@FAIL threw") }}\n{after}print("@@DONE")\n'
            yield Piece(f"{name}:{title}", "unit", text)
    elif "-verify" in joined and re.search(r"typecheck|-emit-sil|-emit-ir|-c ", joined):
        # tinyswift has no time limit for expressions to be too complex for.
        if SKIPPED_OPTIONS.search(joined) or "in reasonable time" in src:
            return
        defines = re.findall(r"-D\s*(\w+)", joined)
        types_only = "-typecheck" in joined and not re.search(r"-emit-|-c ", joined)
        errors = expected_errors(src)
        decls = [c for c in body if c.is_decl]
        for c in body:
            mine = {l for l in errors if c.line <= l <= c.end_line}
            used = needed([c], decls + ([] if c.is_decl else [c]), everything=bool(mine))
            # An error in something the piece needs decides its fate instead.
            if any(l for d in used if d is not c for l in errors if d.line <= l <= d.end_line):
                continue
            text, lines, at = "", set(), 1
            for d in used:
                if d is c:
                    lines = {l - c.line + at for l in mine}
                text += d.text + "\n"
                at += d.text.count("\n") + 1
            if types_only:
                # Swift's type checker does not mind a missing `return`.
                while STUB.search(text):
                    text = STUB.sub(r"\1{ fatalError() }", text)
            yield Piece(f"{name}:{c.line}", "verify", text, lines=lines, defines=defines)
    elif m := re.search(
        r"%target-(?:run-simple-swift\S*|run-stdlib-swift\S*|run|jit-run)\b[^|&]*(?:2>&1)?\s*\|\s*%?FileCheck(.*)", joined
    ):
        if re.search(r"%S/|%target-build-swift-dylib|-emit-library|-emit-module|-module-name|not --crash|env ", joined):
            return
        prefixes = re.findall(r"-?-check-prefix(?:es)?[= ]+\"?([\w,-]+)", m[1])
        defines = re.findall(r"-D\s*(\w+)", joined)
        yield Piece(name, "output", src, prefixes=prefixes, defines=defines)
    elif re.search(r"%target-(run-simple-swift|run-stdlib-swift)", joined) and "|" not in joined:
        # A program that only has to run to its end.
        yield Piece(name, "output", src, prefixes=None, defines=re.findall(r"-D\s*(\w+)", joined))


def first_closure(chunk):
    """Where the last trailing closure of `suite.test(...) {` opens."""
    depth, opening = 0, -1
    for i, c in enumerate(chunk.code):
        if c in "([{":
            if c == "{" and depth == 0:
                opening = i
            depth += 1
        elif c in ")]}":
            depth -= 1
    return opening


def execute(command, cwd, timeout):
    try:
        p = subprocess.run(command, cwd=cwd, capture_output=True, timeout=timeout,
                           stdin=subprocess.DEVNULL, close_fds=False)
        return p.returncode, p.stdout.decode(errors="replace"), p.stderr.decode(errors="replace")
    except subprocess.TimeoutExpired:
        return "timeout", "", ""


def compiler_crashed(code, err):
    return code not in (0, 1) or "panicked at" in err or "internal compiler error" in err


def run_piece(piece, options):
    """(status, detail) of a piece."""
    with tempfile.TemporaryDirectory(prefix="swift-suite-", dir=options.scratch) as dir:
        main = os.path.join(dir, "main.swift")
        with open(main, "w") as f:
            f.write(piece.source)
        flags = [x for d in getattr(piece, "defines", []) for x in ("-D", d)]
        # Not just `check`: valid code must get through lowering too.
        code, _, err = execute([options.tinyswift, "emit-ir", *flags, main], dir, 20)
        if compiler_crashed(code, err):
            return "crash", f"emit-ir: {code} {err[:400]}"
        found = [(int(l), m) for l, m in re.findall(r"main\.swift:(\d+):\d+: error: (.*)", err)]
        if piece.kind == "verify" and piece.lines:
            if code == 0:
                return "wrong", "accepted, but Swift reports an error"
            if any(l in piece.lines for l, _ in found):
                return "pass", ""
            return "unsupported", found[0][1] if found else err[:200]
        if code != 0:
            return "unsupported", found[0][1] if found else err[:200]
        if piece.kind == "verify":
            return "pass", ""
        for backend in options.backends:
            exe = os.path.join(dir, "main-" + backend)
            code, _, err = execute(
                [options.tinyswift, "build", *flags, f"--backend={backend}", main, "-o", exe], dir, 60)
            if code != 0:
                return "crash", f"{backend} build: {code} {err[:400]}"
            code, out, err = execute([exe], dir, 30)
            problem = judge(piece, code, out, err, main, dir, options)
            if problem:
                return "wrong", f"{backend}: {problem}"
        return "pass", ""


def judge(piece, code, out, err, main, dir, options):
    if code == "timeout":
        return "ran for more than 30 seconds"
    if piece.kind == "unit":
        failed = re.findall(r"@@FAIL.*", out)
        if failed:
            return failed[0]
        if "@@CRASH" in out:
            return None if code != 0 and "@@DONE" not in out else "should have trapped"
        return None if code == 0 and "@@DONE" in out else f"exit code {code}: {err[:300]}"
    if code != 0:
        return f"exit code {code}: {err[:300]}"
    if piece.prefixes is None:
        return None
    output = os.path.join(dir, "output")
    with open(output, "w") as f:
        f.write(out)
    prefixes = ["--check-prefixes=" + ",".join(piece.prefixes)] if piece.prefixes else []
    code, _, err = execute(
        [options.filecheck, main, "--allow-empty", f"--input-file={output}", *prefixes], dir, 20)
    return None if code == 0 else err[:500]


def find_filecheck():
    for name in ["FileCheck"] + [f"/usr/lib/llvm-{v}/bin/FileCheck" for v in range(22, 13, -1)]:
        if path := shutil.which(name):
            return path
    sys.exit("FileCheck not found (it is in Ubuntu's llvm-18-tools)")


def read_list(name):
    path = os.path.join(SUITE, name)
    if not os.path.exists(path):
        return {}
    entries = (l.rstrip("\n").split("  # ", 1) for l in open(path) if l.strip() and l[0] != "#")
    return {e[0]: e[1] if len(e) > 1 else "" for e in entries}


def main():
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("swift", help="a checkout of swiftlang/swift")
    parser.add_argument("--update", action="store_true", help="rewrite passing.txt")
    parser.add_argument("--only", default="", help="only pieces whose name contains this")
    parser.add_argument("--kind", choices=["output", "unit", "verify"])
    parser.add_argument("--show", default="", help="print pieces with this status")
    parser.add_argument("--source", action="store_true", help="print the pieces' source instead of running")
    parser.add_argument("--backends", default="c,cranelift,llvm", help="which ones to run programs with")
    parser.add_argument("--passing", action="store_true", help="only run the pieces in passing.txt")
    parser.add_argument("--shard", default="1/1", help="run part N of M")
    parser.add_argument("--json", help="write every result to this file")
    parser.add_argument("--jobs", type=int, default=os.cpu_count())
    parser.add_argument("--tinyswift", default=os.path.join(REPO, "target", "release", "tinyswift"))
    options = parser.parse_args()
    options.backends = options.backends.split(",")
    options.tinyswift = os.path.abspath(options.tinyswift)
    options.filecheck = find_filecheck()

    # Inherited by everything the script starts.
    resource.setrlimit(resource.RLIMIT_AS, (8 << 30, 8 << 30))
    # One byte, not zero: with that, Linux does not hand a trap's core dump to
    # a program either (Ubuntu's waits 30 seconds for the one before it).
    resource.setrlimit(resource.RLIMIT_CORE, (1, 1))

    shim = chunks(open(os.path.join(SUITE, "StdlibUnittest.swift")).read())
    found = []
    for tree in ("test", "validation-test"):
        for dir, _, names in os.walk(os.path.join(options.swift, tree)):
            for n in sorted(names):
                path = os.path.join(dir, n)
                name = os.path.relpath(path, options.swift)
                if n.endswith(".swift") and not SKIPPED_DIRS.search("/" + name) and not SKIPPED_FILES.match(name):
                    found += pieces(path, name, shim)
    found.sort(key=lambda p: p.name)
    passing, known = read_list("passing.txt"), read_list("known.txt")
    part, parts = map(int, options.shard.split("/"))
    work = [p for p in found
            if options.only in p.name and options.kind in (None, p.kind)
            and (not options.passing or p.name in passing)][part - 1::parts]
    if options.source:
        for p in work:
            print(f"// {p.name} ({p.kind})\n{p.source}")
        return 0

    with tempfile.TemporaryDirectory(prefix="swift-suite-") as scratch:
        options.scratch = scratch
        with concurrent.futures.ThreadPoolExecutor(options.jobs) as pool:
            results = list(pool.map(lambda p: run_piece(p, options), work))

    if options.json:
        with open(options.json, "w") as f:
            json.dump([[p.name, p.kind, *r] for p, r in zip(work, results)], f)
    table = collections.defaultdict(collections.Counter)
    problems = []
    for p, (status, detail) in zip(work, results):
        table[p.kind][status] += 1
        if status and status == options.show:
            print(f"{status}: {p.name}: {detail}")
        if status in ("wrong", "crash") and p.name not in known:
            problems.append(f"{status}: {p.name}: {detail}")
        elif status != "pass" and p.name in passing:
            problems.append(f"no longer passes: {p.name}: {detail}")
        elif status == "pass" and p.name in known:
            problems.append(f"passes now, so delete it from known.txt: {p.name}")
    for kind, counts in sorted(table.items()):
        print(f"{kind:8}" + "".join(f"{counts[s]:7} {s}" for s in ("pass", "unsupported", "wrong", "crash")))
    if options.update:
        now = {p.name for p, r in zip(work, results) if r[0] == "pass"}
        now |= set(passing) - {p.name for p in work}
        with open(os.path.join(SUITE, "passing.txt"), "w") as f:
            f.write("".join(n + "\n" for n in sorted(now)))
        return 0
    if problems and not options.show:
        print("\n".join(problems))
    return bool(problems)


if __name__ == "__main__":
    sys.exit(main())
