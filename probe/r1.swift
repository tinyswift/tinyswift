struct P { var a: UInt8; var b: UInt32 }
func f() {
  let ps = [P(a: 1, b: 2)]
  let r = ps.span.bytes
  print(r.byteCount, r.unsafeLoad(fromByteOffset: 4, as: UInt32.self))
  var xs: [UInt8] = [0, 0, 0, 0, 0, 0, 0, 0]
  var m = xs.mutableSpan
  var w = m.mutableBytes
  w.storeBytes(of: 1.5, as: Double.self)
  w.storeBytes(of: 3, toByteOffset: 1, as: Int32.self)
  print(xs)
  print(r.unsafeLoad(as: Int.self))
  let e: [Int] = []
  print(e.span.bytes.isEmpty, e.span.bytes.byteCount)
  let a = RawSpan(); let b = Span<Int>(); print(a.byteCount, b.count)
  var c = r; c = xs.span.bytes; print(c.byteCount)
}
f()
