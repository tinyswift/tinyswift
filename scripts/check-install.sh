#!/bin/sh
# Installs tinyswift from a directory of downloads with install.sh, in a home
# directory of its own, and follows the getting started guide with it.
#
#   scripts/check-install.sh target/downloads
#
# As root on Linux (in a container) it first installs what the guide needs.
set -eu
cd "$(dirname "$0")/.."
TINYSWIFT_DOWNLOADS=$(cd "$1" && pwd)
export TINYSWIFT_DOWNLOADS
unset TINYSWIFT_HOME
HOME=$(mktemp -d)
export HOME
trap 'rm -rf "$HOME"' EXIT

echo "== Install"
sh install.sh

if [ "$(uname -s)" = Linux ] && [ "$(id -u)" = 0 ]; then
    echo "== Install a C compiler, clang, curl and Python"
    if command -v apt-get >/dev/null; then
        export DEBIAN_FRONTEND=noninteractive
        apt-get update -qq
        apt-get install -qq -y gcc libc6-dev clang curl python3 >/dev/null
        # Ubuntu 22.04 has clang 14, which is too old, and newer ones.
        if clang --version | grep -q 'version 14'; then
            apt-get install -qq -y clang-15 >/dev/null
            ln -sf /usr/bin/clang-15 /usr/local/bin/clang
        fi
    elif command -v apk >/dev/null; then
        apk add --quiet build-base clang curl python3
    elif command -v dnf >/dev/null; then
        dnf install -q -y gcc clang curl python3
    fi
fi

echo "== Follow the guide"
PATH=$HOME/.tinyswift/bin:$PATH python3 scripts/check-guide.py docs/getting-started.md

echo "== Install again, as an update"
sh install.sh
"$HOME/.tinyswift/bin/tinyswift" --version
