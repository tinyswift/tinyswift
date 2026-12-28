#!/usr/bin/env python3
"""Benchmarks against Swift, Go and Rust: the programs in benchmarks/, each
written in Swift, Go and Rust, built with each language's usual release
settings. tinyswift and Apple's Swift compiler get the same source.

    scripts/bench.py                    # all of them; takes a few minutes
    scripts/bench.py fib words          # some
    scripts/bench.py --runs 11 --json results.json

Needs Go, rustc, a C compiler and clang, and takes Swift along if there is a
swiftc. The tinyswift compiler is
$TINYSWIFT, else target/release/tinyswift, which it builds.

A program that prints something else in one language than in the others is
an error. Every program runs --runs times; the runs of all languages take
turns, so that a slow moment of the machine doesn't hit just one of them.
The tables have medians.
"""

import argparse
import json
import os
import pathlib
import platform
import shutil
import statistics
import subprocess
import sys
import tempfile
import time

ROOT = pathlib.Path(__file__).resolve().parent.parent
PROGRAMS = ["hello", "fib", "sieve", "nbody", "fannkuch", "trees", "sort", "words", "lines", "parallel"]
CONFIGS = [
    "tinyswift (LLVM)",
    "tinyswift (C)",
    "tinyswift (Cranelift)",
    "Swift",
    "Go",
    "Rust",
    "Rust, overflow checks",
]
if not shutil.which("swiftc"):
    print("note: there is no swiftc, so this leaves out Swift", file=sys.stderr)
    CONFIGS.remove("Swift")


def build_command(config: str, tinyswift: str, name: str, exe: str) -> list[str]:
    source = f"benchmarks/{name}"
    # What `cargo build --release` passes for a program of one file.
    rust = ["rustc", "--edition=2024", "-C", "opt-level=3", "-C", "strip=debuginfo", "-o", exe, f"{source}.rs"]
    # What `swift build -c release` passes, and the standard library in the
    # executable, as in the other languages. macOS has it in the system.
    swift = ["swiftc", "-O", "-whole-module-optimization", f"{source}.swift", "-o", exe]
    if sys.platform != "darwin":
        swift.append("-static-stdlib")
    return {
        "Swift": swift,
        "tinyswift (LLVM)": [tinyswift, "build", "--backend=llvm", f"{source}.swift", "-o", exe],
        "tinyswift (C)": [tinyswift, "build", "--backend=c", f"{source}.swift", "-o", exe],
        "tinyswift (Cranelift)": [tinyswift, "build", "--backend=cranelift", f"{source}.swift", "-o", exe],
        "Go": ["go", "build", "-o", exe, f"{source}.go"],
        "Rust": rust,
        "Rust, overflow checks": [*rust, "-C", "overflow-checks=on"],
    }[config]


def write_log(path: pathlib.Path) -> None:
    """The input of `lines`: a million lines of a web server's log."""
    seed = 42
    with open(path, "w", encoding="ascii") as f:
        for i in range(1_000_000):
            seed = (seed * 1_103_515_245 + 12345) & 0x7FFF_FFFF
            f.write(f"10.0.{seed % 256}.{i % 256} /items/{seed // 256 % 5000} 200 {seed % 50000}\n")
            if i % 1000 == 0:
                f.write("a line that is not a request\n")


def measure(launcher: str, command: list[str], stdin: pathlib.Path | None = None) -> tuple[float, float, str]:
    """Runs a command; returns its wall time in seconds, its peak memory in
    MB and what it printed."""
    with open(stdin or os.devnull, "rb") as source, tempfile.TemporaryFile() as out:
        read, write = os.pipe()
        process = subprocess.Popen(
            ["sh", "-c", f'exec "$@" 3>&{write}', "sh", launcher, *command],
            stdin=source,
            stdout=out,
            cwd=ROOT,
            pass_fds=[write],
        )
        os.close(write)
        with os.fdopen(read) as report:
            measured = report.read().split()
        if process.wait() != 0:
            sys.exit(f"error: {' '.join(command)} failed with {process.returncode}")
        out.seek(0)
        unit = 1024 * 1024 if sys.platform == "darwin" else 1024
        return int(measured[0]) / 1e9, int(measured[1]) / unit, out.read().decode()


def machine() -> dict[str, str]:
    def first_line(*command: str) -> str:
        return subprocess.run(command, capture_output=True, text=True, check=True).stdout.splitlines()[0]

    cpu = platform.processor() or platform.machine()
    if sys.platform == "darwin":
        cpu = first_line("sysctl", "-n", "machdep.cpu.brand_string")
    elif os.path.exists("/proc/cpuinfo"):
        lines = pathlib.Path("/proc/cpuinfo").read_text().splitlines()
        cpu = next((l.split(": ")[1] for l in lines if l.startswith("model name")), cpu)
    about = {
        "CPU": f"{cpu}, {os.cpu_count()} cores",
        "System": f"{platform.system()} {platform.release()}",
        "C compiler": first_line(os.environ.get("CC", "cc"), "--version"),
        "clang": first_line("clang", "--version"),
        "Go": first_line("go", "version"),
        "Rust": first_line("rustc", "--version"),
    }
    if "Swift" in CONFIGS:
        about["Swift"] = first_line("swiftc", "--version")
    return about


def table(title: str, results: dict, key: str, unit: str, digits: int) -> str:
    lines = [f"### {title}", "", f"| | {' | '.join(CONFIGS)} |", "|---" * (len(CONFIGS) + 1) + "|"]
    for name, row in results.items():
        cells = [f"{row[config][key]:.{digits}f}" for config in CONFIGS]
        best = min(cells, key=float)
        cells = [f"**{cell} {unit}**" if cell == best else f"{cell} {unit}" for cell in cells]
        lines.append(f"| `{name}` | {' | '.join(cells)} |")
    return "\n".join(lines) + "\n"


def main() -> None:
    parser = argparse.ArgumentParser(description="Benchmarks against Swift, Go and Rust.")
    parser.add_argument("programs", nargs="*", help=", ".join(PROGRAMS))
    parser.add_argument("--runs", type=int, default=5)
    parser.add_argument("--json", type=pathlib.Path, help="also write every single measurement here")
    options = parser.parse_args()
    if unknown := set(options.programs) - set(PROGRAMS):
        parser.error(f"there is no benchmark {', '.join(sorted(unknown))}")
    for tool in ["go", "rustc", "clang"]:
        if not shutil.which(tool):
            sys.exit(f"error: the benchmarks need {tool}")
    tinyswift = os.environ.get("TINYSWIFT")
    if not tinyswift:
        subprocess.run(["cargo", "build", "--quiet", "--release"], cwd=ROOT, check=True)
        tinyswift = str(ROOT / "target/release/tinyswift")
    # Every build compiles the program anew. Go keeps its compiled standard
    # library, as the other two come with theirs.
    os.environ["TINYSWIFT_NO_CACHE"] = "1"

    results: dict[str, dict] = {}
    with tempfile.TemporaryDirectory() as tmp:
        log = pathlib.Path(tmp, "log.txt")
        write_log(log)
        launcher = str(pathlib.Path(tmp, "measure"))
        subprocess.run([os.environ.get("CC", "cc"), "-O2", "-o", launcher, "benchmarks/measure.c"], cwd=ROOT, check=True)
        for name in options.programs or PROGRAMS:
            print(f"{name}...", file=sys.stderr, flush=True)
            row = {c: {"build_times": [], "run_times": [], "memory": []} for c in CONFIGS}
            exes = {c: str(pathlib.Path(tmp, f"{name}-{i}")) for i, c in enumerate(CONFIGS)}
            for config in CONFIGS:
                command = build_command(config, tinyswift, name, exes[config])
                if config == "Go":
                    # Fills Go's cache of its standard library.
                    measure(launcher, command)
                for i in range(options.runs):
                    fresh = command
                    if config == "Go":
                        # Go caches the program too, unless a flag changes.
                        fresh = [*command[:2], f"-gcflags=-trimpath=/{time.time_ns()}", *command[2:]]
                    row[config]["build_times"].append(measure(launcher, fresh)[0])
                row[config]["size"] = os.path.getsize(exes[config]) / 1e6
            expected = None
            for _ in range(options.runs):
                for config in CONFIGS:
                    wall, memory, printed = measure(launcher, [exes[config]], log if name == "lines" else None)
                    row[config]["run_times"].append(wall)
                    row[config]["memory"].append(memory)
                    if expected is None:
                        expected = printed
                    elif printed != expected:
                        sys.exit(f"error: {name} prints this with {config}:\n{printed}instead of:\n{expected}")
            for cell in row.values():
                cell["run"] = statistics.median(cell["run_times"])
                cell["run_ms"] = cell["run"] * 1000
                cell["build"] = statistics.median(cell["build_times"])
                cell["peak"] = statistics.median(cell["memory"])
            results[name] = row

    about = machine()
    for what, value in about.items():
        print(f"* {what}: {value}")
    print(f"* Median of {options.runs} runs\n")
    timed = {n: r for n, r in results.items() if n != "hello"}
    if timed:
        print(table("Run time", timed, "run", "s", 2))
    if "hello" in results:
        print(table("Start and exit", {"hello": results["hello"]}, "run_ms", "ms", 1))
    print(table("Peak memory", results, "peak", "MB", 1))
    print(table("Build time", results, "build", "s", 2))
    print(table("Executable size", results, "size", "MB", 2))
    if options.json:
        options.json.write_text(json.dumps({"machine": about, "runs": options.runs, "results": results}, indent=1))


main()
