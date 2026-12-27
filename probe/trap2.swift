func f() { let xs: [UInt8] = [1, 2, 3, 4, 5, 6, 7, 8]; print(xs.span.bytes.unsafeLoad(fromByteOffset: 2, as: UInt32.self)) }
f()
