func read<T: BitwiseCopyable>(_ r: RawSpan, at i: Int, as type: T.Type) -> T {
    r.unsafeLoadUnaligned(fromByteOffset: i, as: T.self)
}
func size<T: BitwiseCopyable>(_ s: Span<T>) -> Int { s.bytes.byteCount }
enum E: UInt8 { case a, b }
func f() {
    let xs: [Double] = [1.5, 2]
    print(read(xs.span.bytes, at: 8, as: Double.self), size(xs.span))
    let bs = [true, false]
    print(bs.span.bytes.byteCount, bs.span.bytes.unsafeLoad(as: Bool.self))
    let es: [E] = [.b]
    print(es.span.bytes.unsafeLoad(as: UInt8.self))
    let u = "héy".utf8.span
    print(u.count, u.bytes.byteCount)
    var a: InlineArray<3, UInt16> = [1, 2, 3]
    print(a.span.bytes.byteCount)
    var am = a.mutableSpan
    am[0] = 5
    print(a[0])
}
f()
