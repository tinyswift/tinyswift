#!/usr/bin/env bash
# Checks tests/rejected.txt against the official Swift toolchain: programs
# that break one rule each, and valid ones close to them. Each starts with a
# line `// name: line:column message` with tinyswift's first error, or
# `// name: ok`. Swift must accept the same programs, and report an error on
# the same line of the others; its words may differ.
set -euo pipefail
cd "$(dirname "$0")/.."
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
export work
awk '/^\/\/ /{f=sprintf("%s/%04d.swift", ENVIRON["work"], ++n)} {print > f}' tests/rejected.txt
# `-emit-sil` also finds what needs the flow of control, such as a missing
# return, which `-typecheck` leaves out.
find "$work" -name '*.swift' -print0 |
    xargs -0 -P "$(nproc)" -I{} sh -c 'swiftc -emit-sil -o /dev/null {} > {}.log 2>&1 || true'
status=0
count=0
for f in "$work"/*.swift; do
    count=$((count + 1))
    name=$(sed -n '1s|^// \([^:]*\): .*|\1|p' "$f")
    want=$(sed -n '1s|^// [^:]*: ||p' "$f")
    errors=$(grep -E '^[^ ].*\.swift:[0-9]+:[0-9]+: error: ' "$f.log" | sed -E 's/^.*\.swift:([0-9]+:[0-9]+): error: /\1 /' || true)
    if [ "$want" = ok ]; then
        [ -z "$errors" ] && continue
    # (Swift says what a class lacks where the class ends: after its line.)
    elif grep -qE "^(${want%%:*}:|$((${want%%:*} + 1)):1 )" <<<"$errors"; then
        continue
    fi
    echo "FAIL $name: tinyswift says '$want', Swift says:"
    echo "${errors:-ok}" | sed 's/^/    /'
    status=1
done
echo "$count programs"
exit $status
