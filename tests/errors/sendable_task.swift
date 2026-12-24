// expect-error: 7:20: type 'Buffer' does not conform to protocol 'Sendable'
class Buffer {
    var bytes: [UInt8] = []
}

func load() async -> Int {
    let t = Task { Buffer() }
    return await t.value.bytes.count
}
