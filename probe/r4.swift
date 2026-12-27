func f(_ s: Span<UInt8>) { let a: Int = s.bytes.unsafeLoad(as: Int.self); print(a); print(s.bytes.unsafeLoad(as: String.self)) }
f([1].span)
