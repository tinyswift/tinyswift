#!/usr/bin/env bash
# Build-time and run-time benchmarks: the programs in benchmarks/, written
# in tinyswift (Swift), Go and Rust, each built with its usual release
# settings. Prints a Markdown table (best of RUNS runs, default 3).
#
#   scripts/bench.sh            # every benchmark
#   scripts/bench.sh fib nbody  # some of them
set -euo pipefail
cd "$(dirname "$0")/.."
RUNS=${RUNS:-3}
export TINYSWIFT_NO_CACHE=1
cargo build -q --release
TS=$PWD/target/release/tinyswift
OUT=$(mktemp -d)
trap 'rm -rf "$OUT"' EXIT

now() { date +%s.%N; }
# Best wall time in seconds of running "$@" RUNS times (output discarded).
best() {
    local b=""
    for _ in $(seq "$RUNS"); do
        local s e t
        s=$(now)
        "$@" >/dev/null
        e=$(now)
        t=$(echo "$e - $s" | bc)
        if [ -z "$b" ] || [ "$(echo "$t < $b" | bc)" = 1 ]; then b=$t; fi
    done
    printf '%.2f' "$b"
}

names=("$@")
if [ ${#names[@]} -eq 0 ]; then
    names=(fib sieve nbody trees words)
fi

echo "| benchmark | tinyswift (C) | tinyswift (LLVM) | tinyswift (Cranelift) | Go | Rust |"
echo "|---|---|---|---|---|---|"
for n in "${names[@]}"; do
    row="| $n"
    for backend in c llvm cranelift; do
        exe=$OUT/$n-$backend
        b=$(best "$TS" build --backend=$backend benchmarks/$n.swift -o "$exe")
        r=$(best "$exe")
        row="$row | ${r} s (build ${b} s)"
    done
    b=$(best go build -o "$OUT/$n-go" benchmarks/$n.go)
    r=$(best "$OUT/$n-go")
    row="$row | ${r} s (build ${b} s)"
    b=$(best rustc -C opt-level=3 -o "$OUT/$n-rs" benchmarks/$n.rs)
    r=$(best "$OUT/$n-rs")
    row="$row | ${r} s (build ${b} s)"
    echo "$row |"
done
