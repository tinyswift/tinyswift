#!/usr/bin/env python3
"""Runs the Swift project's own benchmarks with tinyswift.

    git clone --depth 1 --branch swift-6.2-RELEASE https://github.com/swiftlang/swift
    scripts/swift-bench.py swift              # check against tests/swift-suite
    scripts/swift-bench.py swift --update     # record what builds now
    scripts/swift-bench.py swift --time       # and compare speed with swiftc -O

Each file of benchmark/single-source is built as it is, together with a small
replacement for the module that they share (tests/swift-suite/TestsUtils.swift).
The benchmarks check their own results. A file ends up as one of these:

* pass:         every benchmark in it ran and got the right result.
* unsupported:  it uses something that tinyswift lacks.
* wrong:        a result was wrong, or the program crashed.
* crash:        the compiler crashed or produced code that doesn't build.

tests/swift-suite/benchmarks.txt lists the files that must keep passing. With
--time, Swift compiles the same files, and the slowest benchmarks compared
with Swift come first. Times are the best of several runs, in nanoseconds for
one iteration; they are for finding what is slow, not for publishing.
"""

import argparse
import collections
import concurrent.futures
import os
import re
import resource
import shutil
import subprocess
import sys
import tempfile

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
SUITE = os.path.join(REPO, "tests", "swift-suite")

MAIN = """
// Runs a benchmark until it takes long enough to time, and prints the best
// time of an iteration.
func run(_ b: BenchmarkInfo) {
    let clock = ContinuousClock()
    let least: Duration = .milliseconds(%d)
    b.setUpFunction?()
    var count = 1
    var time = clock.measure { b.runFunction(count) }
    while time < least && count < 1_000_000_000 {
        count *= time * 10 < least ? 10 : 2
        time = clock.measure { b.runFunction(count) }
    }
    for _ in 0..<%d {
        let again = clock.measure { b.runFunction(count) }
        if again < time {
            time = again
        }
    }
    b.tearDownFunction?()
    let (seconds, atto) = time.components
    print("@@", b.name, (Double(seconds) * 1e9 + Double(atto) / 1e9) / Double(count))
}

func runAll(_ all: [BenchmarkInfo]) {
    for b in all {
        run(b)
    }
}

func runAll(_ b: BenchmarkInfo) {
    run(b)
}

runAll(benchmarks)
print("@@DONE")
"""


def execute(command, cwd, timeout):
    try:
        p = subprocess.run(command, cwd=cwd, capture_output=True, timeout=timeout, stdin=subprocess.DEVNULL)
        return p.returncode, p.stdout.decode(errors="replace"), p.stderr.decode(errors="replace")
    except subprocess.TimeoutExpired:
        return "timeout", "", ""


def measure(exe, dir):
    """The benchmarks' times by name, or what went wrong."""
    code, out, err = execute([exe], dir, 300)
    if code != 0 or "@@DONE" not in out:
        return f"exit code {code}: {err.strip()[-300:]}"
    return {n: float(t) for n, t in re.findall(r"^@@ (\S+) (\S+)$", out, re.M)}


def run_file(name, options):
    """(status, detail, times by back end) of a benchmark file."""
    path = os.path.join(options.scratch, name)
    os.makedirs(path)
    with open(os.path.join(options.swift, "benchmark", "single-source", name + ".swift")) as f:
        source = f.read()
    source = re.sub(r"(?m)^import TestsUtils\b", "", source)
    # A module of several files is called `main` here. Some have a type with
    # the module's name.
    if not re.search(rf"\b(class|struct|enum) {name}\b", source):
        source = source.replace(name + ".", "main.")
    with open(os.path.join(path, name + ".swift"), "w") as f:
        f.write(source)
    shutil.copy(os.path.join(SUITE, "TestsUtils.swift"), path)
    with open(os.path.join(path, "main.swift"), "w") as f:
        f.write(MAIN % ((20, 4) if options.time else (1, 0)))
    sources = [name + ".swift", "TestsUtils.swift", "main.swift"]
    code, _, err = execute([options.tinyswift, "emit-ir", *sources], path, 60)
    if code not in (0, 1) or "panicked at" in err:
        return "crash", f"emit-ir: {code} {err[:400]}", {}
    if code != 0:
        found = re.search(r"\w+\.swift:\d+:\d+: error: .*", err)
        return "unsupported", found[0] if found else err[:200], {}
    times = {}
    for backend in options.backends:
        exe = os.path.join(path, backend)
        code, _, err = execute(
            [options.tinyswift, "build", f"--backend={backend}", *sources, "-o", exe], path, 120)
        if code != 0:
            return "crash", f"{backend} build: {code} {err[:400]}", {}
        # Timed ones run one after another, later.
        if not options.time:
            result = measure(exe, path)
            if isinstance(result, str):
                return "wrong", f"{backend}: {result}", {}
    if options.time:
        exe = os.path.join(path, "swift")
        code, _, err = execute(["swiftc", "-O", "-wmo", "-module-name", "main", *sources, "-o", exe], path, 600)
        if code != 0:
            print(f"swiftc cannot build {name}: {err[:400]}")
            return "pass", "", {}
        times["swift"] = None
    return "pass", "", times


def compare(names, options):
    """Times every program alone, and prints how they compare with Swift."""
    rows = []
    for name in names:
        path = os.path.join(options.scratch, name)
        all = {kind: measure(os.path.join(path, kind), path) for kind in ("swift", *options.backends)}
        bad = [f"{kind}: {r}" for kind, r in all.items() if isinstance(r, str)]
        if bad:
            print(f"wrong: {name}: {'; '.join(bad)}")
            continue
        for b, swift in all["swift"].items():
            rows.append((b, swift, [all[kind].get(b) for kind in options.backends]))
    rows.sort(key=lambda r: -r[2][0] / max(r[1], 1e-3))
    print("| Benchmark | Swift (ns) | " + " | ".join(f"{b} (ns) | {b} / Swift" for b in options.backends) + " |")
    print("| --- |" + " ---: |" * (1 + 2 * len(options.backends)))
    for name, swift, times in rows:
        cells = " | ".join(f"{t:,.1f} | {t / max(swift, 1e-3):.2f}" for t in times)
        print(f"| {name} | {swift:,.1f} | {cells} |")
    if rows:
        # The geometric mean, of those where Swift's optimizer left some work.
        kept = [r for r in rows if r[1] >= 1]
        for k, backend in enumerate(options.backends):
            product = 1.0
            for _, swift, times in kept:
                product *= (max(times[k], 1e-3) / swift) ** (1 / len(kept))
            print(f"\n{backend}: {product:.2f} times Swift's time (geometric mean of {len(kept)})")


def main():
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("swift", help="a checkout of swiftlang/swift")
    parser.add_argument("--update", action="store_true", help="rewrite benchmarks.txt")
    parser.add_argument("--only", default="", help="only files whose name matches this regular expression")
    parser.add_argument("--show", default="", help="print the files with this status")
    parser.add_argument("--time", action="store_true", help="compare speed with swiftc")
    parser.add_argument("--backends", default="llvm,c,cranelift")
    parser.add_argument("--jobs", type=int, default=os.cpu_count())
    parser.add_argument("--tinyswift", default=os.path.join(REPO, "target", "release", "tinyswift"))
    options = parser.parse_args()
    options.backends = options.backends.split(",")
    options.tinyswift = os.path.abspath(options.tinyswift)
    resource.setrlimit(resource.RLIMIT_CORE, (1, 1))

    listed = os.path.join(SUITE, "benchmarks.txt")
    passing = set()
    if os.path.exists(listed):
        with open(listed) as f:
            passing = {l.strip() for l in f if l.strip() and not l.startswith("#")}
    names = sorted(f[:-6] for f in os.listdir(os.path.join(options.swift, "benchmark", "single-source"))
                   if f.endswith(".swift") and re.search(options.only, f[:-6]))
    if options.time and passing and not options.update:
        names = [n for n in names if n in passing]

    with tempfile.TemporaryDirectory(prefix="swift-bench-") as scratch:
        options.scratch = scratch
        with concurrent.futures.ThreadPoolExecutor(options.jobs) as pool:
            results = dict(zip(names, pool.map(lambda n: run_file(n, options), names)))
        if options.time:
            compare([n for n, r in results.items() if "swift" in r[2]], options)

    counts = collections.Counter(r[0] for r in results.values())
    print("".join(f"{counts[s]:5} {s}" for s in ("pass", "unsupported", "wrong", "crash")))
    failed = False
    for name, (status, detail, _) in results.items():
        if status in ("wrong", "crash") or status != "pass" and name in passing and not options.update:
            print(f"{status}: {name}: {detail}")
            failed = True
        elif status == options.show:
            print(f"{status}: {name}: {detail}")
        elif status == "pass" and passing and name not in passing and not options.update:
            print(f"passes now, so add it to benchmarks.txt (--update): {name}")
    if options.update:
        now = {n for n, r in results.items() if r[0] == "pass"} | (passing - set(names))
        with open(listed, "w") as f:
            f.write("# Files of Swift's benchmark/single-source that tinyswift must build and run\n"
                    "# correctly (scripts/swift-bench.py).\n" + "".join(n + "\n" for n in sorted(now)))
    return failed


if __name__ == "__main__":
    sys.exit(main())
