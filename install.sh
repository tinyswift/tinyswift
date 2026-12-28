#!/bin/sh
# Installs tinyswift for this user, without root:
#
#   curl -fsSL https://raw.githubusercontent.com/tinyswift/tinyswift/main/install.sh | sh
#
# It downloads a release from GitHub, checks it against the release's
# SHA-256 checksums and unpacks it into ~/.tinyswift. It changes nothing else:
# it prints the line that puts tinyswift on your PATH. Running it again
# updates tinyswift; deleting ~/.tinyswift removes it.
#
#   TINYSWIFT_VERSION    the version to install, such as 0.1.0 (default: the latest)
#   TINYSWIFT_HOME       where to install (default: ~/.tinyswift)
#   TINYSWIFT_DOWNLOADS  where to get the archives and SHA256SUMS from: an
#                        https URL or a directory (default: GitHub)
set -eu

fail() {
    echo "error: $1" >&2
    exit 1
}

# Everything is in a function, so that a script cut off during its download
# does nothing.
main() {
    releases=https://github.com/tinyswift/tinyswift/releases
    home=${TINYSWIFT_HOME:-$HOME/.tinyswift}

    os=$(uname -s)
    arch=$(uname -m)
    case $os in
        Linux) os=linux ;;
        Darwin)
            os=macos
            # A shell that runs under Rosetta on Apple silicon says x86_64.
            if [ "$(sysctl -n sysctl.proc_translated 2>/dev/null)" = 1 ]; then arch=aarch64; fi
            ;;
        *) fail "there is no tinyswift for $os yet (on Windows, use WSL)" ;;
    esac
    case $arch in
        x86_64 | amd64) arch=x86_64 ;;
        aarch64 | arm64) arch=aarch64 ;;
        riscv64) [ "$os" = linux ] || fail "there is no tinyswift for $os on $arch" ;;
        *) fail "there is no tinyswift for $arch processors" ;;
    esac
    platform=$os-$arch

    # An update replaces directories such as bin, so never do that in a
    # directory that is not tinyswift's own, such as /usr/local.
    marker=$home/.installed-by-tinyswift
    if [ -d "$home" ] && [ -n "$(ls -A "$home")" ] && [ ! -f "$marker" ]; then
        fail "$home has other files in it; set TINYSWIFT_HOME to a directory of its own"
    fi

    if [ -n "${TINYSWIFT_DOWNLOADS:-}" ]; then
        from=$TINYSWIFT_DOWNLOADS
    elif [ -n "${TINYSWIFT_VERSION:-}" ]; then
        from=$releases/download/v$TINYSWIFT_VERSION
    else
        from=$releases/latest/download
    fi

    tmp=$(mktemp -d)
    trap 'rm -rf "$tmp"' EXIT
    fetch SHA256SUMS || fail "cannot download $from/SHA256SUMS (is there a release yet? see $releases)"
    line=$(grep -- "  tinyswift-${TINYSWIFT_VERSION:-.*}-$platform\.tar\.gz\$" "$tmp/SHA256SUMS") ||
        fail "the release has no download for $platform"
    [ "$(echo "$line" | wc -l)" -eq 1 ] || fail "$from has several versions; set TINYSWIFT_VERSION to choose one"
    archive=${line##* }
    echo "Downloading $archive"
    fetch "$archive" || fail "cannot download $from/$archive"
    [ "$(checksum "$tmp/$archive")" = "${line%% *}" ] || fail "$archive is damaged: its checksum is wrong"

    tar -xzf "$tmp/$archive" -C "$tmp"
    new=$tmp/${archive%.tar.gz}
    "$new/bin/tinyswift" --version >/dev/null || fail "tinyswift does not run on this computer"
    mkdir -p "$home"
    touch "$marker"
    for item in bin packages examples docs licenses README.md LICENSE; do
        rm -rf "${home:?}/$item"
        if [ -e "$new/$item" ]; then mv "$new/$item" "$home/"; fi
    done

    echo "Installed $("$home/bin/tinyswift" --version) in $home"
    if ! command -v "${CC:-cc}" >/dev/null 2>&1; then
        echo
        echo "tinyswift needs a C compiler to make executables. Install one with:"
        if [ "$os" = macos ]; then
            echo "    xcode-select --install"
        elif command -v apk >/dev/null 2>&1; then
            echo "    apk add build-base"
        elif command -v dnf >/dev/null 2>&1; then
            echo "    sudo dnf install gcc"
        elif command -v pacman >/dev/null 2>&1; then
            echo "    sudo pacman -S gcc"
        else
            echo "    sudo apt install gcc libc6-dev"
        fi
    fi
    case :$PATH: in
        *":$home/bin:"*) ;;
        *)
            echo
            echo "Add it to your PATH, in ~/.profile, ~/.bashrc or ~/.zshrc:"
            echo "    export PATH=\"$home/bin:\$PATH\""
            ;;
    esac
}

# Gets the file $1 from the release into $tmp.
fetch() {
    case $from in
        https://*)
            if command -v curl >/dev/null 2>&1; then
                curl -fsSL --proto '=https' -o "$tmp/$1" "$from/$1"
            else
                wget -q -O "$tmp/$1" "$from/$1"
            fi
            ;;
        *) cp "$from/$1" "$tmp/$1" ;;
    esac
}

checksum() {
    if command -v sha256sum >/dev/null 2>&1; then
        sha256sum "$1" | cut -d ' ' -f 1
    else
        shasum -a 256 "$1" | cut -d ' ' -f 1
    fi
}

main
