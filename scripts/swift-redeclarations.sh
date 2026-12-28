#!/usr/bin/env bash
# Prints Swift's errors for each program in tests/redeclarations/programs.txt.
set -euo pipefail
cd "$(dirname "$0")/.."
work=$(mktemp -d)
awk -v dir="$work" '/^\/\/ /{n++; f=sprintf("%s/%04d.swift", dir, n)} {print > f}' tests/redeclarations/programs.txt
export work
ls "$work" | xargs -P "$(nproc)" -I{} sh -c 'swiftc -typecheck "$work/{}" > "$work/{}.log" 2>&1 || true'
for f in "$work"/*.swift; do
    echo "RD $(sed -n '1s|^// ||p' "$f")| $(sed -nE 's/^.*\.swift:([0-9]+:[0-9]+): error: (.*)$/\1 \2/p' "$f.log" | awk '!s[$0]++' | paste -sd'|')"
done
