#!/usr/bin/env bash
# Builds every run test with AddressSanitizer and UndefinedBehaviorSanitizer
# and checks that output still matches. Catches reference-counting bugs
# (use-after-free, double free) in generated code and the runtime.
set -euo pipefail
cd "$(dirname "$0")/.."
cargo build --quiet
cc="${CC:-cc}"
tmp="$(mktemp -d)"
status=0
for f in tests/run/*.swift; do
    ./target/debug/tinyswift emit-c "$f" > "$tmp/prog.c"
    "$cc" -std=gnu11 -g -O1 -w -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -fno-omit-frame-pointer "$tmp/prog.c" -o "$tmp/prog" -lm
    set +e
    # `name.in` is the program's standard input, `// args:` its arguments.
    input="${f%.swift}.in"
    [ -f "$input" ] || input=/dev/null
    # shellcheck disable=SC2046
    ASAN_OPTIONS=detect_leaks=1 "$tmp/prog" $(sed -n 's|^// args: ||p' "$f") < "$input" > "$tmp/out" 2> "$tmp/err"
    set -e
    if grep -q "Sanitizer\|runtime error" "$tmp/err"; then
        echo "FAIL (sanitizer): $f"; cat "$tmp/err"; status=1; continue
    fi
    if ! diff -q "$tmp/out" "${f%.swift}.out" > /dev/null; then
        echo "FAIL (output differs): $f"; diff "$tmp/out" "${f%.swift}.out" || true; status=1; continue
    fi
    echo "ok: $f"
done
rm -rf "$tmp"
exit $status
