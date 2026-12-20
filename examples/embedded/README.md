# Firmware in tinyswift

These programs run on microcontrollers. They use `--no-alloc`, so they never
touch a heap, and Swift's `_Volatile` module for the hardware's registers:

```swift
import _Volatile

let odr = VolatileMappedRegister<UInt32>(unsafeBitPattern: 0x4002_0014)
odr.store(odr.load() | 1 << 5)
```

`load()` and `store(_:)` read and write the register exactly once each
(volatile accesses in the generated C). Registers hold `UInt8`, `UInt16`,
`UInt32` or `UInt64` (or the signed types). Only the C backend has physical
addresses, so firmware is built with `emit-c` and the board's C toolchain.

| Example | Board | CPU | Tested |
|---|---|---|---|
| [`qemu-mps2`](qemu-mps2) | Arm MPS2 AN385 | Cortex-M3 | runs under QEMU in CI |
| [`rp2040`](rp2040) | Raspberry Pi Pico | Cortex-M0+ | compiled in CI |
| [`stm32f4`](stm32f4) | Nucleo-F401RE | Cortex-M4F | compiled in CI |
| [`esp32c6`](esp32c6) | ESP32-C6 DevKit | RISC-V (RV32IMAC) | compiled in CI |

None of the board examples has been tried on real hardware yet. They follow
the chips' reference manuals. Reports are welcome.

## Running the Cortex-M3 example under QEMU

`qemu-mps2` is complete firmware: `startup.c` holds the vector table, the
reset handler and the C library's hooks, so `print` writes to the board's
UART. The program also drives the UART's registers directly.

```
tinyswift emit-c --no-alloc qemu-mps2/main.swift -o fw.c
arm-none-eabi-gcc -mcpu=cortex-m3 -mthumb -Os -std=c11 --specs=nano.specs \
    -nostartfiles -T qemu-mps2/link.ld fw.c qemu-mps2/startup.c -o fw.elf -lm
qemu-system-arm -M mps2-an385 -nographic -semihosting -kernel fw.elf
```

The image is about 9 KB.

## The boards

Generate C with `tinyswift emit-c --no-alloc <board>/main.swift -o main.c` and add
`main.c` to the vendor's project, which provides the startup code, clocks
and flashing:

* RP2040: a Pico SDK project (`add_executable(blink main.c)`), flashed as
  a UF2. The SDK's boot stage 2 and runtime call `main`.
* STM32F4: an STM32CubeIDE or `arm-none-eabi-gcc` project with the
  device's startup file and linker script (`-mcpu=cortex-m4 -mthumb
  -mfloat-abi=hard -mfpu=fpv4-sp-d16`).
* ESP32-C6: an ESP-IDF project with `main.c` in the main component. The
  example drives GPIO 8. On the DevKit, GPIO 8 drives an addressable RGB
  LED, so connect a plain LED to another pin and change `pin`.

`scripts/embedded.sh` builds everything here (it is the CI job
"Embedded").
