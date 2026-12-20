// Firmware for the Arm MPS2 board with a Cortex-M3 (QEMU's mps2-an385).
// `print` goes to the board's UART (see startup.c); the UART registers are
// also driven directly with `VolatileMappedRegister`.
import _Volatile

struct UART {
    let data: VolatileMappedRegister<UInt32>
    let state: VolatileMappedRegister<UInt32>
    let ctrl: VolatileMappedRegister<UInt32>

    init(base: UInt) {
        data = VolatileMappedRegister<UInt32>(unsafeBitPattern: base)
        state = VolatileMappedRegister<UInt32>(unsafeBitPattern: base + 4)
        ctrl = VolatileMappedRegister<UInt32>(unsafeBitPattern: base + 8)
    }

    func enable() {
        ctrl.store(ctrl.load() | 1)
    }

    func send(_ byte: UInt8) {
        while state.load() & 1 != 0 {}
        data.store(UInt32(byte))
    }

    func sendNumber(_ n: Int) {
        if n >= 10 {
            sendNumber(n / 10)
        }
        send(UInt8(48 + n % 10))
    }
}

func fib(_ n: Int) -> Int {
    return n < 2 ? n : fib(n - 1) + fib(n - 2)
}

let uart = UART(base: 0x4000_4000)
uart.enable()
print("Hello from tinyswift on a Cortex-M3!")
for i in 0..<5 {
    print("fib", i * 5, "=", fib(i * 5))
}
// Straight to the hardware: "42\n".
uart.sendNumber(42)
uart.send(10)
