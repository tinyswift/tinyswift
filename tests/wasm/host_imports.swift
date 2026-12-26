// Functions the host provides, imported with `@_extern(wasm)`, for a core
// module (tests/support/wasm_imports.mjs is the host).

@_extern(wasm, module: "env", name: "add")
func add(_ a: Int32, _ b: Int32) -> Int32
@_extern(wasm, module: "env", name: "scale")
func scale(_ x: Double, by f: Float) -> Double
@_extern(wasm, module: "env", name: "low_byte")
func lowByte(_ x: Int) -> UInt8
@_extern(wasm, module: "env", name: "signed_byte")
func signedByte(_ x: Int) -> Int8
@_extern(wasm, module: "env", name: "negate")
func not(_ b: Bool) -> Bool
@_extern(wasm, module: "text", name: "log")
func log(_ text: UnsafePointer<UInt8>, _ count: Int32)
@_extern(wasm, module: "text", name: "never")
func never()

func show(_ s: String) {
    let bytes = Array(s.utf8)
    let p = UnsafeMutablePointer<UInt8>.allocate(capacity: bytes.count)
    for (i, b) in bytes.enumerated() {
        p[i] = b
    }
    log(UnsafePointer(p), Int32(bytes.count))
    p.deallocate()
}

print(add(40, 2), add(-5, 2), scale(1.5, by: 3))
print(lowByte(0x1ff), signedByte(0x1ff), not(true), not(false))
show("from Swift 🌍")
