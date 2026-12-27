func f() { let xs = [1, 2]; print(xs.span.bytes.unsafeLoad(fromByteOffset: -1, as: UInt8.self)) }
f()
