#!/bin/sh
# Cross-compiles every run test (and the task tests) with the Cranelift backend to AArch64 and
# RISC-V 64 Linux (statically linked, with the GCC cross toolchains as
# linkers) and runs them under qemu-user, and builds them as static musl
# executables for x86-64. Needs, on x86-64 Debian/Ubuntu:
#   apt-get install qemu-user gcc-aarch64-linux-gnu gcc-riscv64-linux-gnu musl-tools
set -eu
cd "$(dirname "$0")/.."
cargo build --release
bin=target/release/tinyswift
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
# Many tests end with a trap, and qemu-aarch64 writes 4 GB for each.
ulimit -c 0
fail=0
for spec in "aarch64-unknown-linux-gnu aarch64-linux-gnu-gcc qemu-aarch64" \
    "riscv64gc-unknown-linux-gnu riscv64-linux-gnu-gcc qemu-riscv64" \
    "x86_64-unknown-linux-musl musl-gcc env" \
    "aarch64-unknown-linux-gnu aarch64-linux-gnu-gcc qemu-aarch64 parallel" \
    "riscv64gc-unknown-linux-gnu riscv64-linux-gnu-gcc qemu-riscv64 parallel" \
    "x86_64-unknown-linux-musl musl-gcc env parallel"; do
    set -- $spec
    count=0
    files="tests/run/*.swift tests/tasks/*.swift"
    # The runtime of multi-threaded programs, on the tests that lean on it.
    unset TINYSWIFT_PARALLEL
    if [ "${4:-}" = parallel ]; then
        export TINYSWIFT_PARALLEL=1
        files="tests/run/*weak*.swift tests/run/*throw*.swift tests/run/dict*.swift tests/run/str*.swift tests/tasks/*.swift"
    fi
    for f in $files; do
        grep -q "// flags:" "$f" && continue
        n=$(basename "$f" .swift)
        count=$((count + 1))
        if ! CC=$2 $bin build --backend=cranelift --static --target="$1" "$f" -o "$tmp/$n" 2>"$tmp/err"; then
            echo "FAIL $1 $n: build"; cat "$tmp/err"; fail=1; continue
        fi
        code=0
        # `name.in` is the program's standard input, `// args:` its arguments.
        input=${f%.swift}.in
        [ -f "$input" ] || input=/dev/null
        # shellcheck disable=SC2046
        "$3" "$tmp/$n" $(sed -n 's|^// args: ||p' "$f") <"$input" >"$tmp/out" 2>"$tmp/err" || code=$?
        msg=$(sed -n 's|.*// expect-trap: ||p' "$f")
        if [ -n "$msg" ]; then
            if [ $code = 0 ] || ! grep -qF "$msg" "$tmp/err"; then
                echo "FAIL $1 $n: expected trap '$msg' (status $code)"; fail=1
            fi
        elif [ $code != 0 ]; then
            echo "FAIL $1 $n: status $code"; cat "$tmp/err"; fail=1
        fi
        expected=${f%.swift}.out
        [ -f "$expected" ] || expected=/dev/null
        if ! cmp -s "$tmp/out" "$expected"; then
            echo "FAIL $1 $n: stdout differs"; diff "$expected" "$tmp/out" | head -20; fail=1
        fi
    done
    echo "$1${4:+ ($4)}: $count programs"
done
exit $fail
