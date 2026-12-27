func total(_ r: RawSpan) -> Int {
    var t = 0
    for i in r.byteOffsets { t += Int(r.unsafeLoad(fromByteOffset: i, as: UInt8.self)) }
    return t
}
func f() {
    let xs: [UInt8] = [1, 2, 3, 4, 5, 6]
    let raw = xs.span.bytes
    print(total(raw))
    print(total(raw.extracting(1..<3)))
    print(total(raw.extracting(1...3)))
    print(total(raw.extracting(first: 2)), total(raw.extracting(last: 2)))
    print(total(raw.extracting(droppingFirst: 2)), total(raw.extracting(droppingLast: 2)))
    let part = raw.extracting(2..<4)
    print(part.byteOffsets(of: raw) as Any, raw.byteOffsets(of: part) as Any, part.isIdentical(to: raw))
    print(raw.extracting(...).byteCount, raw.extracting(4...).byteCount, raw.extracting(..<3).byteCount)
    raw.withUnsafeBytes { p in print(p.count) }
}
f()
