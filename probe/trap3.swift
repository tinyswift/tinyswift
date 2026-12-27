func f() { let xs: [UInt8] = [1, 2, 3, 4, 5, 6, 7, 8]; print(xs.span.bytes.extracting(4..<9).byteCount) }
f()
