#!/usr/bin/env bash
# Builds the downloads of a release into target/downloads: for each platform
# tinyswift-<version>-<platform>.tar.gz, and SHA256SUMS. It publishes nothing
# (docs/releasing.md says how a release is made).
#
#   scripts/dist.sh                              # this machine's platform
#   scripts/dist.sh linux-x86_64 linux-aarch64   # some platforms
#
# Platforms: linux-x86_64, linux-aarch64, linux-riscv64 (static executables
# that run on any distribution), macos-aarch64, macos-x86_64 (on a Mac).
# The Linux ones are linked with Zig, which brings the C library:
#   pip install -r scripts/dist-requirements.txt
set -euo pipefail
cd "$(dirname "$0")/.."
version=$(sed -n 's/^version = "\(.*\)"$/\1/p' Cargo.toml | head -1)
out=target/downloads
mkdir -p "$out"

platforms=("$@")
if [ ${#platforms[@]} -eq 0 ]; then
    arch=$(uname -m)
    [ "$arch" = arm64 ] && arch=aarch64
    case $(uname -s) in
        Darwin) platforms=("macos-$arch") ;;
        *) platforms=("linux-$arch") ;;
    esac
fi

for platform in "${platforms[@]}"; do
    build=zigbuild
    case $platform in
        linux-x86_64) target=x86_64-unknown-linux-musl ;;
        linux-aarch64) target=aarch64-unknown-linux-musl ;;
        linux-riscv64) target=riscv64gc-unknown-linux-musl ;;
        macos-aarch64) target=aarch64-apple-darwin build=build ;;
        macos-x86_64) target=x86_64-apple-darwin build=build ;;
        *) echo "error: unknown platform '$platform'" >&2; exit 2 ;;
    esac
    rustup target add "$target"
    case $platform in
        linux-*) export RUSTFLAGS="-C target-feature=+crt-static" ;;
        # The oldest macOS that runs on Apple silicon.
        macos-*) export MACOSX_DEPLOYMENT_TARGET=11.0 ;;
    esac
    cargo $build --locked --profile dist --features mimalloc --target "$target"
    name=tinyswift-$version-$platform
    stage=target/downloads/stage/$name
    rm -rf "$stage"
    mkdir -p "$stage/bin" "$stage/licenses"
    cp "target/$target/dist/tinyswift" "$stage/bin/"
    # Only what git tracks: no build products.
    git archive HEAD packages examples docs/getting-started.md docs/validation.md README.md | tar -x -C "$stage"
    if [ -f LICENSE ]; then cp LICENSE "$stage/"; fi
    python3 scripts/third-party-licenses.py "$target" "$stage/licenses"
    python3 scripts/archive.py "$stage" "$out/$name.tar.gz"
    echo "Built $out/$name.tar.gz"
done
(cd "$out" && python3 ../../scripts/archive.py --checksums "tinyswift-$version"-*.tar.gz > SHA256SUMS)
