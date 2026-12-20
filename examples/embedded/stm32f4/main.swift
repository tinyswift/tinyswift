// Blinks the green LED of a Nucleo-F401RE board (STM32F401, PA5) through
// the chip's registers. Build it with the board's startup code (see
// ../README.md).
import _Volatile

func register(_ address: UInt) -> VolatileMappedRegister<UInt32> {
    return VolatileMappedRegister<UInt32>(unsafeBitPattern: address)
}

// Clock GPIOA (RCC_AHB1ENR bit 0).
let ahb1enr = register(0x4002_3800 + 0x30)
ahb1enr.store(ahb1enr.load() | 1)

// PA5 as an output: MODER bits 11:10 = 01.
let gpioa: UInt = 0x4002_0000
let moder = register(gpioa)
moder.store(moder.load() & ~(3 << 10) | 1 << 10)
let bsrr = register(gpioa + 0x18)

// SysTick counts down from 16 000 at 16 MHz: 1 ms per wrap.
let systick: UInt = 0xe000_e010
register(systick + 4).store(16_000 - 1) // LOAD
register(systick + 8).store(0) // VAL
register(systick).store(5) // CTRL: processor clock, enable

func sleep(milliseconds: Int) {
    let ctrl = register(systick)
    for _ in 0..<milliseconds {
        while ctrl.load() & 1 << 16 == 0 {} // COUNTFLAG
    }
}

while true {
    bsrr.store(1 << 5) // on
    sleep(milliseconds: 500)
    bsrr.store(1 << 21) // off
    sleep(milliseconds: 500)
}
