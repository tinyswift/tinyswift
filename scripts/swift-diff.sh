#!/usr/bin/env bash
# Differential testing against the Swift toolchain: runs every program that
# `TINYSWIFT_DIFF_OUT=<dir> cargo test --test difftest` generated in <dir>
# with `swiftc` and compares its output with tinyswift's (`NNN.out`).
set -uo pipefail
dir=${1:?usage: scripts/swift-diff.sh <dir>}
status=0
checked=0
skipped=0
for f in "$dir"/*.swift; do
    exe="${f%.swift}.exe"
    if ! swiftc -Onone -o "$exe" "$f" 2>/tmp/swift-diff-stderr; then
        # The generator's programs are valid Swift; only a type checker
        # that gives up on a long expression is not tinyswift's problem.
        if grep -q "reasonable time" /tmp/swift-diff-stderr; then
            echo "skip (Swift's type checker gave up): $f"
            skipped=$((skipped + 1))
            continue
        fi
        echo "FAIL (swiftc rejects a program tinyswift accepts): $f"
        cat /tmp/swift-diff-stderr
        status=1
        continue
    fi
    if ! actual=$("$exe"); then
        echo "FAIL (the Swift program trapped): $f"
        status=1
        continue
    fi
    if [ "$actual" != "$(cat "${f%.swift}.out")" ]; then
        echo "FAIL (output differs): $f"
        diff <(echo "$actual") "${f%.swift}.out" | head -20
        status=1
    else
        checked=$((checked + 1))
    fi
done
echo "$checked programs agree with Swift, $skipped skipped"
exit $status
