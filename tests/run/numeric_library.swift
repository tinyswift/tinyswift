// Members of all number types.
let byte: UInt8 = 200
let small: Int8 = -128
let i = -7
let d = 2.5
let f: Float = -1.5
let zero = Int("0") ?? 1
print(small.magnitude, byte.magnitude, i.magnitude, f.magnitude, (-3).magnitude)
print(byte.addingReportingOverflow(100), small.subtractingReportingOverflow(1))
print(i.multipliedReportingOverflow(by: 3), Int.max.multipliedReportingOverflow(by: 2).overflow)
print(small.multipliedReportingOverflow(by: -1), small.dividedReportingOverflow(by: -1))
print(i.dividedReportingOverflow(by: zero).overflow, i.remainderReportingOverflow(dividingBy: 2).partialValue)
print(byte.quotientAndRemainder(dividingBy: 7), small.signum(), byte.isMultiple(of: 50), byte.isMultiple(of: 0))
print(UInt16(0x1234).byteSwapped, (1 as Int).bigEndian, Int32(-2).byteSwapped, byte.littleEndian)
print(byte.advanced(by: -100), byte.distance(to: 10), d.advanced(by: 1), d.distance(to: 1))
print(Int(exactly: 3.0) ?? -1, Int(exactly: 3.5) ?? -1, Int8(exactly: 300) ?? -1, UInt8(exactly: i) ?? 1)
print(UInt64(exactly: Double(UInt64.max)) ?? 1, Int(exactly: -9.223372036854775808e18) ?? 1)
print(Double(exactly: 9007199254740993) ?? -1, Double(exactly: 12) ?? -1, Float(exactly: 0.1) ?? -1, Float(exactly: 16777217) ?? -1)
print(UInt32(bitPattern: -1), Int8(bitPattern: 255), Int(bitPattern: UInt.max), UInt(bitPattern: -2))
print(Float(bitPattern: 0x40490fdb), Float(bitPattern: 1), Float(bitPattern: 0x7f800000), Float(bitPattern: 0x80000000))
print((3.1415927 as Float).bitPattern, f.bitPattern, (1e-45 as Float).bitPattern, (-Float.infinity).bitPattern)
print(f.isNaN, Float.nan.isNaN, f.isInfinite, f.isFinite, f.isZero, f.sign == .minus)
print((2 as Float).squareRoot(), f.rounded(), f.rounded(.up), (7.5 as Float).truncatingRemainder(dividingBy: 2))
print(d.nextUp, d.nextDown, d.ulp, (0.0).nextUp, Double.infinity.nextDown)
print(d.exponent, d.significand, (0.1).exponent, (0.1).significand, 5e-324.exponent, 5e-324.significand)
print(d.isNormal, 5e-324.isSubnormal, d.isEqual(to: 2.5), d.isLess(than: 2), d.isLessThanOrEqualTo(2.5))
print(Double(sign: .minus, exponent: 2, significand: 1.5), Double(sign: .plus, exponent: -1074, significand: 1))
print(Double.nan, Double.ulpOfOne, Double.leastNormalMagnitude, Double.leastNonzeroMagnitude)
print(Float.ulpOfOne, Float.leastNormalMagnitude, Float.leastNonzeroMagnitude)
