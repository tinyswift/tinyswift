struct P { var a: Int32; var b: UInt8; var c: Int64 }
func f() {
    let xs: [UInt32] = [1, 0x01020304, 7]
    let raw = xs.span.bytes
    print(raw.byteCount, raw.isEmpty, raw.byteOffsets)
    print(raw.unsafeLoad(fromByteOffset: 4, as: UInt32.self))
    print(raw.unsafeLoad(fromByteOffset: 4, as: UInt8.self), raw.unsafeLoad(as: UInt32.self))
    print(raw.unsafeLoadUnaligned(fromByteOffset: 5, as: UInt16.self))
    let ps = [P(a: 1, b: 2, c: 3), P(a: 4, b: 5, c: 6)]
    let pr = ps.span.bytes
    print(pr.byteCount, pr.unsafeLoad(fromByteOffset: 24, as: Int64.self))
    print(pr.unsafeLoad(fromByteOffset: 16, as: P.self))
}
f()
