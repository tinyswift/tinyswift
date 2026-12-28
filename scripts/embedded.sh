#!/bin/sh
# Builds the firmware examples in examples/embedded with --no-alloc and the
# C backend: runs the Cortex-M3 one under QEMU (mps2-an385) and checks its
# UART output, and compiles the board examples (RP2040, STM32F4, ESP32-C6)
# for their CPUs. Needs, on Debian/Ubuntu:
#   apt-get install gcc-arm-none-eabi libnewlib-arm-none-eabi qemu-system-arm \
#       gcc-riscv64-unknown-elf picolibc-riscv64-unknown-elf
set -eu
cd "$(dirname "$0")/.."
scripts/bootstrap.sh >/dev/null
bin=target/selfhost/bin/tinyswift
# Nothing here needs the C back end in Rust.
export TINYSWIFT_ONLY_PORTED=1
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
dir=examples/embedded

cflags="-Os -Wno-all -Werror=implicit-function-declaration -std=c11 -ffunction-sections -fdata-sections"
$bin emit-c --no-alloc $dir/qemu-mps2/main.swift -o "$tmp/mps2.c"
arm-none-eabi-gcc -mcpu=cortex-m3 -mthumb $cflags --specs=nano.specs \
    -nostartfiles -Wl,--gc-sections -T $dir/qemu-mps2/link.ld \
    "$tmp/mps2.c" $dir/qemu-mps2/startup.c -o "$tmp/mps2.elf" -lm 2>"$tmp/ld.log" ||
    { cat "$tmp/ld.log"; exit 1; }
arm-none-eabi-size "$tmp/mps2.elf"
timeout 30 qemu-system-arm -M mps2-an385 -nographic -semihosting -kernel "$tmp/mps2.elf" >"$tmp/out.txt"
cat > "$tmp/want.txt" <<'OUT'
Hello from tinyswift on a Cortex-M3!
fib 0 = 0
fib 5 = 5
fib 10 = 55
fib 15 = 610
fib 20 = 6765
42
OUT
tr -d '\r' <"$tmp/out.txt" | diff "$tmp/want.txt" -
echo "ok: qemu-mps2 (Cortex-M3 under QEMU)"

# Printing what needs working memory: 4 KiB for `Double`, none in the heap.
$bin emit-c --no-alloc tests/run/heapless_values.swift -o "$tmp/values.c"
arm-none-eabi-gcc -mcpu=cortex-m3 -mthumb $cflags --specs=nano.specs -nostartfiles -Wl,--gc-sections \
    -T $dir/qemu-mps2/link.ld "$tmp/values.c" $dir/qemu-mps2/startup.c -o "$tmp/values.elf" -lm 2>"$tmp/ld.log" ||
    { cat "$tmp/ld.log"; exit 1; }
timeout 30 qemu-system-arm -M mps2-an385 -nographic -semihosting -kernel "$tmp/values.elf" >"$tmp/out.txt"
tr -d '\r' <"$tmp/out.txt" | diff tests/run/heapless_values.out -
echo "ok: heapless values (Cortex-M3 under QEMU)"

for spec in "rp2040 arm-none-eabi-gcc -mcpu=cortex-m0plus -mthumb" \
    "stm32f4 arm-none-eabi-gcc -mcpu=cortex-m4 -mthumb -mfloat-abi=hard -mfpu=fpv4-sp-d16" \
    "esp32c6 riscv64-unknown-elf-gcc -march=rv32imac_zicsr -mabi=ilp32 --specs=picolibc.specs"; do
    set -- $spec
    board=$1
    shift
    $bin emit-c --no-alloc $dir/$board/main.swift -o "$tmp/$board.c"
    "$@" $cflags -c "$tmp/$board.c" -o "$tmp/$board.o"
    echo "ok: $board"
done

# A program that uses the heap: its memory is an array of 1 MiB.
$bin emit-c tests/embedded/heap.swift -o "$tmp/heap.c"
arm-none-eabi-gcc -mcpu=cortex-m3 -mthumb $cflags -w --specs=nano.specs -nostartfiles -Wl,--gc-sections \
    -DTS_MEMORY="(1 << 20)" -T $dir/qemu-mps2/link.ld "$tmp/heap.c" $dir/qemu-mps2/startup.c \
    -o "$tmp/heap.elf" -lm 2>"$tmp/ld.log" || { cat "$tmp/ld.log"; exit 1; }
timeout 30 qemu-system-arm -M mps2-an385 -nographic -semihosting -kernel "$tmp/heap.elf" >"$tmp/out.txt"
tr -d '\r' <"$tmp/out.txt" | diff tests/embedded/heap.out -
echo "ok: heap (Cortex-M3 under QEMU)"
