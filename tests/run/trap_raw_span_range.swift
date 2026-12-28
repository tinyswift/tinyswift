// expect-trap: Fatal error: Byte offset range out of bounds
func f() {
    let xs: [UInt8] = [1, 2, 3, 4, 5]
    print(xs.span.bytes.unsafeLoad(fromByteOffset: 1, as: UInt8.self))
    print(xs.span.bytes.unsafeLoad(fromByteOffset: 2, as: UInt32.self))
}
f()
