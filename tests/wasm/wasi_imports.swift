// WASI 0.2 functions imported with `@_extern(wasm)`, for components.

@_extern(wasm, module: "wasi:clocks/monotonic-clock@0.2.0", name: "now")
func monotonicNow() -> UInt64
@_extern(wasm, module: "wasi:clocks/monotonic-clock@0.2.0", name: "subscribe-duration")
func subscribe(duration: UInt64) -> Int32
@_extern(wasm, module: "wasi:io/poll@0.2.0", name: "[method]pollable.block")
func block(pollable: Int32)
@_extern(wasm, module: "wasi:io/poll@0.2.0", name: "[method]pollable.ready")
func isReady(pollable: Int32) -> Bool
@_extern(wasm, module: "wasi:io/poll@0.2.0", name: "[resource-drop]pollable")
func drop(pollable: Int32)
@_extern(wasm, module: "wasi:io/poll@0.2.0", name: "poll")
func poll(_ list: UnsafePointer<Int32>, _ count: Int32, _ result: UnsafeMutablePointer<UInt32>)
@_extern(wasm, module: "wasi:random/random@0.2.0", name: "get-random-bytes")
func randomBytes(count: UInt64, _ result: UnsafeMutablePointer<UInt32>)
@_extern(wasm, module: "wasi:cli/environment@0.2.0", name: "get-arguments")
func getArguments(_ result: UnsafeMutablePointer<UInt32>)
@_extern(wasm, module: "wasi:random/random@0.2.0", name: "get-random-u64")
func neverCalled() -> UInt64

func at(_ address: UInt32) -> UnsafeMutableRawPointer {
    return UnsafeMutableRawPointer(bitPattern: Int(address))!
}

let start = monotonicNow()
let timer = subscribe(duration: 20_000_000)
print(isReady(pollable: timer))
block(pollable: timer)
print(isReady(pollable: timer), monotonicNow() - start >= 20_000_000)
drop(pollable: timer)

// Lists come back as an address and a count, in memory the program frees.
let result = UnsafeMutablePointer<UInt32>.allocate(capacity: 2)
var total = 0
for _ in 0..<1000 {
    randomBytes(count: 10_000, result)
    let bytes = at(result[0]).assumingMemoryBound(to: UInt8.self)
    total += Int(result[1])
    if bytes[0] == bytes[1] && bytes[1] == bytes[2] && bytes[2] == bytes[3] && bytes[3] == bytes[9999] {
        print("not very random")
    }
    bytes.deallocate()
}
print(total)

let pollables = UnsafeMutablePointer<Int32>.allocate(capacity: 2)
pollables[0] = subscribe(duration: 60_000_000_000)
pollables[1] = subscribe(duration: 1)
poll(UnsafePointer(pollables), 2, result)
let ready = at(result[0]).assumingMemoryBound(to: UInt32.self)
print("ready:", result[1], ready[0])
ready.deallocate()
drop(pollable: pollables[0])
drop(pollable: pollables[1])
pollables.deallocate()

getArguments(result)
let list = at(result[0]).assumingMemoryBound(to: UInt32.self)
for i in 1..<Int(result[1]) {
    let text = at(list[2 * i]).assumingMemoryBound(to: UInt8.self)
    var bytes: [UInt8] = []
    for k in 0..<Int(list[2 * i + 1]) {
        bytes.append(text[k])
    }
    print(String(decoding: bytes, as: UTF8.self))
}
// The program's own arguments and clock go through the adapter.
print(CommandLine.arguments.count, ContinuousClock().now.duration(to: ContinuousClock().now) >= .zero)
result.deallocate()
