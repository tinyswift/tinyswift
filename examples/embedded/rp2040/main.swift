// Blinks the LED of a Raspberry Pi Pico (RP2040, GPIO 25) through the
// chip's registers. Build it into a Pico SDK project (see ../README.md).
import _Volatile

func register(_ address: UInt) -> VolatileMappedRegister<UInt32> {
    return VolatileMappedRegister<UInt32>(unsafeBitPattern: address)
}

let led: UInt32 = 1 << 25

// Take IO_BANK0 (bit 5) and PADS_BANK0 (bit 8) out of reset, through the
// RESETS block's atomic clear alias, and wait until they are done.
let resetsClear = register(0x4000_c000 + 0x3000)
let resetDone = register(0x4000_c008)
resetsClear.store(1 << 5 | 1 << 8)
while resetDone.load() & (1 << 5 | 1 << 8) != (1 << 5 | 1 << 8) {}

// GPIO 25 is driven by the single-cycle IO block (function 5).
register(0x4001_4000 + 25 * 8 + 4).store(5)
let sio: UInt = 0xd000_0000
register(sio + 0x24).store(led) // GPIO_OE_SET
let toggle = register(sio + 0x1c) // GPIO_OUT_XOR
let timer = register(0x4005_4028) // TIMERAWL: microseconds

while true {
    toggle.store(led)
    let start = timer.load()
    while timer.load() &- start < 500_000 {}
}
