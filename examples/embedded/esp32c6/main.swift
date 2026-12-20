// Blinks an LED on GPIO 8 of an ESP32-C6 (RISC-V) through the chip's
// registers. Build it into an ESP-IDF project (see ../README.md).
import _Volatile

func register(_ address: UInt) -> VolatileMappedRegister<UInt32> {
    return VolatileMappedRegister<UInt32>(unsafeBitPattern: address)
}

let pin: UInt32 = 8
let gpio: UInt = 0x6009_1000
let ioMux: UInt = 0x6009_0000

// IO_MUX_GPIO8: function 1 (GPIO), then route the GPIO output matrix's
// simple output (signal 128) to the pin and enable it.
register(ioMux + 4 + 4 * UInt(pin)).store(1 << 12)
register(gpio + 0x554 + 4 * UInt(pin)).store(128)
register(gpio + 0x24).store(1 << pin) // GPIO_ENABLE_W1TS
let set = register(gpio + 0x08) // GPIO_OUT_W1TS
let clear = register(gpio + 0x0c) // GPIO_OUT_W1TC

func spin(_ n: Int) {
    let status = register(gpio + 0x44) // GPIO_STATUS: a read the compiler keeps
    for _ in 0..<n {
        _ = status.load()
    }
}

while true {
    set.store(1 << pin)
    spin(2_000_000)
    clear.store(1 << pin)
    spin(2_000_000)
}
