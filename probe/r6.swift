func f() { var xs: [UInt32] = [1, 2]; var m = xs.mutableSpan; var r = m.mutableBytes; var q = r.extracting(4..<8); q.storeBytes(of: 7, as: UInt8.self); print(q.byteCount); r.storeBytes(of: 1, as: UInt8.self)
 var k = m.extracting(1..<2); k[0] = 9; print(xs) }
f()
