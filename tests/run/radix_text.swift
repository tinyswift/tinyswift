// `String(_:radix:)` with every kind of integer.
let small: UInt8 = 250
let big: UInt64 = .max
let low: Int8 = .min
print(String(small, radix: 16), String(big, radix: 16), String(big, radix: 2).count)
print(String(low, radix: 10), String(Int.min, radix: 16), String(Int64(-255), radix: 36))
print(String(255, radix: 16, uppercase: true), String(UInt32(0), radix: 8))
print([UInt8](repeating: 171, count: 2).map { String($0, radix: 16) }.joined())
