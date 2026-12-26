#!/usr/bin/env bash
# Builds the `tinyswift` command that is written in tinyswift (selfhost/):
# the Rust compiler builds a first copy, and that copy builds the one in
# target/selfhost/bin, next to the Rust compiler, which it uses to optimize
# and generate code, as `tinyswift-backend`.
set -euo pipefail
cd "$(dirname "$0")/.."
cargo build --release
bin=target/selfhost/bin
mkdir -p "$bin"
sources=$(ls selfhost/*.swift selfhost/driver/*.swift | grep -v '^selfhost/support.swift$')
cp target/release/tinyswift "$bin/tinyswift-backend"
# shellcheck disable=SC2086
"$bin/tinyswift-backend" build --backend=cranelift $sources -o target/selfhost/first
# shellcheck disable=SC2086
TINYSWIFT_BACKEND=$bin/tinyswift-backend target/selfhost/first build $sources -o "$bin/tinyswift"
rm target/selfhost/first
echo "Built $bin/tinyswift"
