#!/usr/bin/env bash
# Checks that every tinyswift test program is also valid Swift with the same
# output when run by the official Swift toolchain. Trap tests are skipped.
set -euo pipefail
cd "$(dirname "$0")/.."
status=0
for f in tests/run/*.swift; do
    if grep -q "expect-trap" "$f"; then continue; fi
    expected="${f%.swift}.out"
    # `// swift-flags: ...` adds swiftc options (such as experimental features).
    flags=$(sed -n 's|^// swift-flags: ||p' "$f")
    # `name.in` is the program's standard input, `// args:` its arguments.
    args=$(sed -n 's|^// args: ||p' "$f")
    input="${f%.swift}.in"
    [ -f "$input" ] || input=/dev/null
    if [ -n "$flags" ]; then
        # shellcheck disable=SC2086
        run() { swiftc $flags -o /tmp/swift-compat-exe "$f" 2>/tmp/swift-stderr && /tmp/swift-compat-exe $args <"$input"; }
    else
        # shellcheck disable=SC2086
        run() { swift "$f" $args <"$input"; }
    fi
    if ! actual=$(run 2>/tmp/swift-stderr); then
        echo "FAIL (swift error): $f"; cat /tmp/swift-stderr; echo "$actual"; status=1; continue
    fi
    if [ "$actual" != "$(cat "$expected")" ]; then
        echo "FAIL (output differs): $f"
        diff <(echo "$actual") "$expected" || true
        status=1
    else
        echo "ok: $f"
    fi
done
for f in examples/*.swift benchmarks/*.swift; do
    flags=$(sed -n 's|^// swift-flags: ||p' "$f")
    # shellcheck disable=SC2086
    swiftc -typecheck $flags "$f" || { echo "FAIL (typecheck): $f"; status=1; }
done
exit $status
