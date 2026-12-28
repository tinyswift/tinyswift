// expect-trap: Fatal error: load from misaligned raw pointer
func f() {
    let xs: [UInt8] = [1, 0, 2, 0, 0, 0, 0, 0]
    let part = xs.span.bytes.extracting(droppingFirst: 2)
    print(part.unsafeLoad(as: UInt16.self))
    print(part.unsafeLoad(as: UInt32.self))
}
f()
