#!/usr/bin/env python3
"""Collects the licenses of the code that a tinyswift executable contains:
its crates and the Rust standard library.

    scripts/third-party-licenses.py <target triple> <directory>

Fails when a crate comes without a license, so that a new dependency
cannot slip into a release unnoticed.
"""

import json
import pathlib
import shutil
import subprocess
import sys

target, out = sys.argv[1], pathlib.Path(sys.argv[2])
options = ["--locked", "--format-version=1", "--features=mimalloc", f"--filter-platform={target}"]
metadata = json.loads(subprocess.check_output(["cargo", "metadata", *options]))
packages = {p["id"]: p for p in metadata["packages"]}
nodes = {n["id"]: n for n in metadata["resolve"]["nodes"]}

# The crates that end up in the executable: not build scripts and tests.
root = metadata["resolve"]["root"]
linked, todo = set(), [root]
while todo:
    for dep in nodes[todo.pop()]["deps"]:
        if dep["pkg"] not in linked and any(k["kind"] is None for k in dep["dep_kinds"]):
            linked.add(dep["pkg"])
            todo.append(dep["pkg"])

texts: dict[str, list[str]] = {}
for package in sorted((packages[i] for i in linked), key=lambda p: (p["name"], p["version"])):
    name = f"{package['name']} {package['version']} ({package['license']})"
    if not package["license"]:
        sys.exit(f"error: {name} has no license")
    folder = pathlib.Path(package["manifest_path"]).parent
    files = sorted(f for f in folder.iterdir() if f.name.upper().startswith(("LICENSE", "LICENCE", "COPYING", "NOTICE")))
    # Some crates of the wasmtime repository come without its license file;
    # it is the one that cranelift-codegen has.
    if not files and "bytecodealliance" in (package["repository"] or ""):
        codegen = next(p for p in packages.values() if p["name"] == "cranelift-codegen")
        files = [pathlib.Path(codegen["manifest_path"]).parent / "LICENSE"]
    if not files:
        print(f"note: {name} has no license file, only the name of its license", file=sys.stderr)
        texts.setdefault(f"See {package['repository']}", []).append(name)
    for file in files:
        texts.setdefault(file.read_text(encoding="utf-8").strip(), []).append(name)

with open(out / "crates.txt", "w", encoding="utf-8") as f:
    f.write("The tinyswift executable contains these Rust crates, under these licenses.\n")
    for text, names in texts.items():
        f.write(f"\n{'=' * 78}\n" + "\n".join(names) + f"\n{'-' * 78}\n\n{text}\n")

sysroot = pathlib.Path(subprocess.check_output(["rustc", "--print", "sysroot"], text=True).strip())
shutil.copy(sysroot / "share/doc/rust/COPYRIGHT-library.html", out / "rust-standard-library.html")
if "musl" in target:
    import ziglang  # links these builds, and brings musl's sources

    shutil.copy(pathlib.Path(ziglang.__file__).parent / "lib/libc/musl/COPYRIGHT", out / "musl.txt")
