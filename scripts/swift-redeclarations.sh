#!/usr/bin/env bash
# Checks tests/redeclarations.txt against the official Swift toolchain: which
# declarations may share a name. Each program there starts with a line
# `// name: error`, with the place and text of Swift's first error, or
# `// name: ok`.
set -euo pipefail
cd "$(dirname "$0")/.."
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
export work
awk '/^\/\/ /{f=sprintf("%s/%04d.swift", ENVIRON["work"], ++n)} {print > f}' tests/redeclarations.txt
find "$work" -name '*.swift' -print0 |
    xargs -0 -P "$(nproc)" -I{} sh -c 'swiftc -typecheck {} > {}.log 2>&1 || true'
status=0
count=0
for f in "$work"/*.swift; do
    count=$((count + 1))
    name=$(sed -n '1s|^// \([^:]*\): .*|\1|p' "$f")
    want=$(sed -n '1s|^// [^:]*: ||p' "$f")
    got=$(sed -nE 's/^.*\.swift:([0-9]+:[0-9]+): error: (.*)$/\1 \2/p' "$f.log" | head -n 1)
    if [ "${got:-ok}" != "$want" ]; then
        echo "FAIL $name: expected '$want', Swift says '${got:-ok}'"
        status=1
    fi
done
echo "$count programs"
exit $status
