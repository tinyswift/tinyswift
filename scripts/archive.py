#!/usr/bin/env python3
"""Packs a directory into a .tar.gz that depends only on the files in it
(sorted, without owners, dated by the last commit), or prints checksums.

    scripts/archive.py <directory> <archive.tar.gz>
    scripts/archive.py --checksums <file>...     # as `sha256sum` prints them
"""

import gzip
import hashlib
import pathlib
import subprocess
import sys
import tarfile


def pack(directory: pathlib.Path, archive: pathlib.Path) -> None:
    date = int(subprocess.check_output(["git", "log", "-1", "--format=%ct"], text=True))

    def clean(info: tarfile.TarInfo) -> tarfile.TarInfo:
        info.uid = info.gid = 0
        info.uname = info.gname = ""
        info.mtime = date
        info.mode = 0o755 if info.isdir() or info.mode & 0o100 else 0o644
        return info

    paths = sorted(p for p in directory.rglob("*") if not p.is_dir())
    with open(archive, "wb") as raw, gzip.GzipFile("", "wb", 9, raw, mtime=date) as zipped:
        with tarfile.open(fileobj=zipped, mode="w", format=tarfile.USTAR_FORMAT) as tar:
            for path in paths:
                tar.add(path, f"{directory.name}/{path.relative_to(directory).as_posix()}", filter=clean)


if sys.argv[1] == "--checksums":
    for name in sys.argv[2:]:
        print(f"{hashlib.sha256(pathlib.Path(name).read_bytes()).hexdigest()}  {name}")
else:
    pack(pathlib.Path(sys.argv[1]), pathlib.Path(sys.argv[2]))
