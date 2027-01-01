#!/usr/bin/env bash
# Runs the programs in tests/testing with the official Swift toolchain
# (`swift test`) and compares which tests pass, fail, and are skipped, and
# with how many issues, with what `tinyswift test` printed (their .out files).
set -euo pipefail
# (Each line starts with a symbol that is not ASCII.)
export LC_ALL=C.UTF-8
cd "$(dirname "$0")/.."
root=$PWD
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
# One line for each test and suite, without symbols and times.
results() {
    sed -n -E \
        -e "s/^Test Case '([^']*)' (passed|failed|skipped).*/\1 \2/p" \
        -e 's/^. (Test|Suite) (.*) (passed|failed) after [0-9.]+ seconds(.*)\.$/\2 \3\4/p' \
        -e 's/^. (Test|Suite) (.*) skipped.*/\2 skipped/p' "$1" |
        sed -E -e '/^(run with|case passing) /d' -e 's/ with [0-9]+ test cases?//' | sort
}
# The same of what tinyswift prints.
ours() {
    sed -n -E \
        -e 's/^. (Test|Suite) (.*) (passed|failed)(.*)\.$/\2 \3\4/p' \
        -e 's/^. (Test|Suite) (.*) skipped.*/\2 skipped/p' "$1" |
        sed -E -e '/^run with | recorded an issue /d' -e "s/ with [0-9]+ test cases?//" -e "$2" | sort
}
status=0
for f in tests/testing/*.swift; do
    name=$(basename "$f" .swift)
    dir="$work/$name"
    mkdir -p "$dir/Tests/ProgramTests"
    cp "$root/$f" "$dir/Tests/ProgramTests/"
    cat >"$dir/Package.swift" <<'P'
// swift-tools-version: 6.0
import PackageDescription

let package = Package(
    name: "Program", targets: [.testTarget(name: "ProgramTests")], swiftLanguageModes: [.v5])
P
    (cd "$dir" && swift test --no-parallel >"$work/$name.txt" 2>&1) || true
    plain=''
    if grep -q "^import XCTest" "$f"; then
        # (XCTest has no such summary of a class.)
        plain='/^[A-Za-z]*Tests (passed|failed)/d; s/^([A-Za-z]*\.[A-Za-z]*)\(\) (passed|failed|skipped).*/\1 \2/'
    fi
    results "$work/$name.txt" >"$work/theirs"
    ours "${f%.swift}.out" "$plain" >"$work/ours"
    if [ -s "$work/theirs" ] && cmp -s "$work/theirs" "$work/ours"; then
        echo "ok: $f"
    else
        echo "FAIL: $f"
        diff "$work/theirs" "$work/ours" || true
        cat "$work/$name.txt"
        status=1
    fi
done
exit $status
