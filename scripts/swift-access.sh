#!/usr/bin/env bash
# Checks tests/access with the official Swift toolchain: Lib.swift as a
# module of its own, main.swift using it, the module in private/, and that
# Swift rejects each program of uses.swift, private_uses.swift and
# declarations.swift with the error they name.
set -euo pipefail
cd "$(dirname "$0")/../tests/access"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
status=0
swiftc -parse-as-library -emit-module -emit-library -static -module-name Lib \
    -emit-module-path "$work/Lib.swiftmodule" -o "$work/libLib.a" Lib.swift
swiftc -I "$work" main.swift "$work/libLib.a" -o "$work/main"
if diff <("$work/main") main.out; then
    echo "ok: main.swift"
else
    echo "FAIL (output differs): main.swift"
    status=1
fi
swiftc -module-name Main private/*.swift -o "$work/private"
if diff <("$work/private") private/main.out; then
    echo "ok: private"
else
    echo "FAIL (output differs): private"
    status=1
fi
check() { # file, number, swiftc options
    # A `// swift:` line has Swift's error where it is a different one.
    local want=$(sed -n 's|^// swift: ||p' "$work/main.swift")
    want=${want:-$(sed -n 's|^// error: ||p' "$work/main.swift")}
    local err
    if err=$(swiftc -typecheck "${@:3}" "$work/main.swift" 2>&1); then
        echo "FAIL (Swift accepts it): $1 $2: $want"
        status=1
    elif ! grep -qF "error: $want" <<<"$err"; then
        echo "FAIL (another error): $1 $2: $want"
        grep "error:" <<<"$err" || true
        status=1
    else
        echo "ok: $1 $2"
    fi
}
for file in uses private_uses declarations; do
    count=$(grep -c '^// ---$' $file.swift)
    for n in $(seq "$count"); do
        {
            if [ $file = uses ]; then echo "import Lib"; fi
            awk -v n="$n" '/^\/\/ ---$/ { i++; next } i == n' $file.swift
        } >"$work/main.swift"
        case $file in
        uses) check $file "$n" -I "$work" ;;
        private_uses) check $file "$n" private/store.swift ;;
        *) check $file "$n" -parse-as-library ;;
        esac
    done
done
exit $status
