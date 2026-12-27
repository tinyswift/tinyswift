func fill(_ r: inout MutableRawSpan) { r.storeBytes(of: 9, toByteOffset: 0, as: UInt8.self) }
func f() {
    var xs: [UInt32] = [1, 2, 3]
    var s = xs.mutableSpan
    do {
        var raw = s.mutableBytes
        raw.storeBytes(of: 0x01020304, toByteOffset: 4, as: UInt32.self)
        raw.storeBytes(of: 5, toByteOffset: 9, as: UInt16.self)
        fill(&raw)
        print(raw.byteCount, raw.isEmpty, raw.byteOffsets, raw.unsafeLoad(fromByteOffset: 4, as: UInt8.self))
        print(raw.bytes.byteCount)
    }
    print(s[1], s.bytes.byteCount)
    print(xs)
    var ys: [UInt8] = [1, 2]
    var ym = ys.mutableSpan
    var yr = ym.mutableBytes
    yr.storeBytes(of: 7, as: UInt8.self)
    print(ys)
}
f()
