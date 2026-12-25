// Integer bit counts, clamping conversions, floating-point strides, the
// sign of a Double and variadic max/min.

for x in stride(from: 0.0, to: 1.0, by: 0.25) {
    print(x)
}
print(stride(from: 1.0, through: 0.0, by: -0.5).map { $0 * 2 })
for i in stride(from: 0, to: 6, by: 2) {
    print(i)
}
print(UInt64(5).leadingZeroBitCount, Int8(1).leadingZeroBitCount, UInt8(0).leadingZeroBitCount)
print(Int(8).trailingZeroBitCount, Int(7).nonzeroBitCount, Int8(-1).nonzeroBitCount, Int32(0).trailingZeroBitCount)
let n = 40
print(n.bitWidth, UInt16(3).bitWidth, n.leadingZeroBitCount)
let neg = -2.5
print(neg.sign == .minus, (0.0).sign == .plus, (-0.0).sign == .minus)
print(Int8(clamping: 300), UInt8(clamping: -5), UInt8(clamping: 300), Int8(clamping: -1000), Int(clamping: UInt64.max))
print(UInt64(clamping: -1), Int16(clamping: UInt8(200)), UInt32(clamping: Int64(5_000_000_000)))
print(max(1, 7, 3), min(4.0, 2.0, 9.5, 3.0), max(2, 5))
let d = 1.5
print(d.bitPattern, Double(bitPattern: 4609434218613702656), Double(bitPattern: d.bitPattern) == d)
print((-0.0).bitPattern >> 63)
