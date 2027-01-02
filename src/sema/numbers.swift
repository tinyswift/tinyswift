// Members of the number types, for both compilers: `x.magnitude` on a `UInt8`
// is `__UInt8_get_magnitude(x)` or, for all integers, `__Integer_get_magnitude(x)`
// (src/sema/library_members.rs, selfhost/library.swift).

func __Integer_addingReportingOverflow<T: FixedWidthInteger>(_ x: T, _ y: T) -> (partialValue: T, overflow: Bool) {
    let sum = x &+ y
    return (sum, y < 0 ? sum > x : sum < x)
}
func __Integer_subtractingReportingOverflow<T: FixedWidthInteger>(_ x: T, _ y: T) -> (partialValue: T, overflow: Bool) {
    let difference = x &- y
    return (difference, y < 0 ? difference < x : difference > x)
}
func __Integer_multipliedReportingOverflow<T: FixedWidthInteger>(_ x: T, by y: T) -> (partialValue: T, overflow: Bool) {
    let product = x &* y
    if y == 0 {
        return (product, false)
    }
    if T.min < 0 && y == 0 &- 1 {
        return (product, x == T.min)
    }
    return (product, product / y != x)
}
func __Integer_multipliedFullWidth<T: FixedWidthInteger>(_ x: T, by y: T) -> (high: T, low: T.Magnitude) {
    if T.bitWidth < 64 {
        let product = T.min < 0 ? Int64(x) &* Int64(y) : Int64(truncatingIfNeeded: UInt64(x) &* UInt64(y))
        return (T(truncatingIfNeeded: product >> T.bitWidth), T.Magnitude(truncatingIfNeeded: product))
    }
    // By halves of 32 bits.
    let (a, b) = (UInt64(truncatingIfNeeded: x), UInt64(truncatingIfNeeded: y))
    let mask: UInt64 = 0xffff_ffff
    let low = (a & mask) * (b & mask)
    let middle = (a >> 32) * (b & mask) + (low >> 32)
    let other = (a & mask) * (b >> 32) + (middle & mask)
    var high = (a >> 32) * (b >> 32) + (middle >> 32) + (other >> 32)
    if x < 0 {
        high = high &- b
    }
    if y < 0 {
        high = high &- a
    }
    return (T(truncatingIfNeeded: high), T.Magnitude(truncatingIfNeeded: a &* b))
}
// By the digits of the quotient in binary, highest first.
func __tsDivideWide(_ high: UInt64, _ low: UInt64, _ by: UInt64) -> (quotient: UInt64, remainder: UInt64) {
    var (rest, out) = (high, low)
    for _ in 0..<64 {
        let carry = rest >> 63
        rest = rest << 1 | out >> 63
        out <<= 1
        if carry == 1 || rest >= by {
            rest = rest &- by
            out |= 1
        }
    }
    return (out, rest)
}
func __Integer_dividingFullWidth<T: FixedWidthInteger>(
    _ x: T, _ dividend: (high: T, low: T.Magnitude)
) -> (quotient: T, remainder: T) {
    precondition(x != 0, "Division by zero")
    let size = T.bitWidth
    let negative = dividend.high < 0
    var low = UInt64(truncatingIfNeeded: dividend.low)
    var high = UInt64(truncatingIfNeeded: dividend.high)
    if size < 64 {
        low |= high << UInt64(size)
        high = negative ? UInt64.max : 0
    }
    if negative {
        low = 0 &- low
        high = ~high &+ (low == 0 ? 1 : 0)
    }
    let by = UInt64(truncatingIfNeeded: x.magnitude)
    precondition(high < by, "Quotient is not representable")
    let (q, r) = __tsDivideWide(high, low, by)
    let quotient = T(truncatingIfNeeded: negative != (x < 0) ? 0 &- q : q)
    precondition((quotient < 0) == (q != 0 && negative != (x < 0)), "Quotient is not representable")
    precondition(UInt64(truncatingIfNeeded: quotient.magnitude) == q, "Quotient is not representable")
    return (quotient, T(truncatingIfNeeded: negative ? 0 &- r : r))
}
func __Integer_dividedReportingOverflow<T: FixedWidthInteger>(_ x: T, by y: T) -> (partialValue: T, overflow: Bool) {
    if y == 0 || (T.min < 0 && y == 0 &- 1 && x == T.min) {
        return (x, true)
    }
    return (x / y, false)
}
func __Integer_remainderReportingOverflow<T: FixedWidthInteger>(
    _ x: T, dividingBy y: T
) -> (partialValue: T, overflow: Bool) {
    if y == 0 {
        return (x, true)
    }
    if T.min < 0 && y == 0 &- 1 {
        return (0, x == T.min)
    }
    return (x % y, false)
}
func __Integer_quotientAndRemainder<T: FixedWidthInteger>(_ x: T, dividingBy y: T) -> (quotient: T, remainder: T) {
    return (x / y, x % y)
}
func __Integer_isMultiple<T: FixedWidthInteger>(_ x: T, of y: T) -> Bool {
    if y == 0 {
        return x == 0
    }
    return __Integer_remainderReportingOverflow(x, dividingBy: y).partialValue == 0
}
func __Integer_signum<T: FixedWidthInteger>(_ x: T) -> T {
    return x == 0 ? 0 : x < 0 ? 0 &- 1 : 1
}
func __Integer_advanced<T: FixedWidthInteger>(_ x: T, by n: Int) -> T {
    return n < 0 ? x - T(0 - n) : x + T(n)
}
func __Integer_distance<T: FixedWidthInteger>(_ x: T, to y: T) -> Int {
    return y < x ? 0 - Int(x - y) : Int(y - x)
}
func __Integer_get_byteSwapped<T: FixedWidthInteger>(_ x: T) -> T {
    var rest = x
    var out: T = 0
    for _ in 0..<(T.bitWidth / 8) {
        out = (T.bitWidth == 8 ? 0 : out << 8) | (rest & 255 as T)
        rest = T.bitWidth == 8 ? 0 : rest >> 8
    }
    return out
}
func __Integer_get_bigEndian<T: FixedWidthInteger>(_ x: T) -> T {
    return __Integer_get_byteSwapped(x)
}
func __Integer_get_littleEndian<T: FixedWidthInteger>(_ x: T) -> T {
    return x
}
func __Int_get_magnitude(_ x: Int) -> UInt {
    return x < 0 ? 0 &- UInt(truncatingIfNeeded: x) : UInt(truncatingIfNeeded: x)
}
func __Int_init(bigEndian x: Int) -> Int {
    return __Integer_get_byteSwapped(x)
}
func __Int_init(littleEndian x: Int) -> Int {
    return x
}
func __Int16_init(bigEndian x: Int16) -> Int16 {
    return __Integer_get_byteSwapped(x)
}
func __Int16_init(littleEndian x: Int16) -> Int16 {
    return x
}
func __Int32_init(bigEndian x: Int32) -> Int32 {
    return __Integer_get_byteSwapped(x)
}
func __Int32_init(littleEndian x: Int32) -> Int32 {
    return x
}
func __Int64_init(bigEndian x: Int64) -> Int64 {
    return __Integer_get_byteSwapped(x)
}
func __Int64_init(littleEndian x: Int64) -> Int64 {
    return x
}
func __UInt_init(bigEndian x: UInt) -> UInt {
    return __Integer_get_byteSwapped(x)
}
func __UInt_init(littleEndian x: UInt) -> UInt {
    return x
}
func __UInt16_init(bigEndian x: UInt16) -> UInt16 {
    return __Integer_get_byteSwapped(x)
}
func __UInt16_init(littleEndian x: UInt16) -> UInt16 {
    return x
}
func __UInt32_init(bigEndian x: UInt32) -> UInt32 {
    return __Integer_get_byteSwapped(x)
}
func __UInt32_init(littleEndian x: UInt32) -> UInt32 {
    return x
}
func __UInt64_init(bigEndian x: UInt64) -> UInt64 {
    return __Integer_get_byteSwapped(x)
}
func __UInt64_init(littleEndian x: UInt64) -> UInt64 {
    return x
}
func __Int8_init(bigEndian x: Int8) -> Int8 {
    return __Integer_get_byteSwapped(x)
}
func __Int8_init(littleEndian x: Int8) -> Int8 {
    return x
}
func __UInt8_init(bigEndian x: UInt8) -> UInt8 {
    return __Integer_get_byteSwapped(x)
}
func __UInt8_init(littleEndian x: UInt8) -> UInt8 {
    return x
}
func __Int_init(bitPattern x: UInt) -> Int {
    return Int(truncatingIfNeeded: x)
}
func __UInt_init(bitPattern x: Int) -> UInt {
    return UInt(truncatingIfNeeded: x)
}
func __Int_init<S: FixedWidthInteger>(exactly x: S) -> Int? {
    let y = Int(truncatingIfNeeded: x)
    return (y < 0) == (x < 0) && S(truncatingIfNeeded: y) == x ? y : nil
}
func __Int_init_exact(_ x: Double) -> Int? {
    if !(x >= -9223372036854775808.0 && x < 9223372036854775808.0) {
        return nil
    }
    let y = Int(x)
    return Double(y) == x ? y : nil
}
func __Int8_get_magnitude(_ x: Int8) -> UInt8 {
    return x < 0 ? 0 &- UInt8(truncatingIfNeeded: x) : UInt8(truncatingIfNeeded: x)
}
func __Int8_init(bitPattern x: UInt8) -> Int8 {
    return Int8(truncatingIfNeeded: x)
}
func __UInt8_init(bitPattern x: Int8) -> UInt8 {
    return UInt8(truncatingIfNeeded: x)
}
func __Int8_init<S: FixedWidthInteger>(exactly x: S) -> Int8? {
    let y = Int8(truncatingIfNeeded: x)
    return (y < 0) == (x < 0) && S(truncatingIfNeeded: y) == x ? y : nil
}
func __Int8_init_exact(_ x: Double) -> Int8? {
    if !(x >= -128.0 && x < 128.0) {
        return nil
    }
    let y = Int8(x)
    return Double(y) == x ? y : nil
}
func __Int16_get_magnitude(_ x: Int16) -> UInt16 {
    return x < 0 ? 0 &- UInt16(truncatingIfNeeded: x) : UInt16(truncatingIfNeeded: x)
}
func __Int16_init(bitPattern x: UInt16) -> Int16 {
    return Int16(truncatingIfNeeded: x)
}
func __UInt16_init(bitPattern x: Int16) -> UInt16 {
    return UInt16(truncatingIfNeeded: x)
}
func __Int16_init<S: FixedWidthInteger>(exactly x: S) -> Int16? {
    let y = Int16(truncatingIfNeeded: x)
    return (y < 0) == (x < 0) && S(truncatingIfNeeded: y) == x ? y : nil
}
func __Int16_init_exact(_ x: Double) -> Int16? {
    if !(x >= -32768.0 && x < 32768.0) {
        return nil
    }
    let y = Int16(x)
    return Double(y) == x ? y : nil
}
func __Int32_get_magnitude(_ x: Int32) -> UInt32 {
    return x < 0 ? 0 &- UInt32(truncatingIfNeeded: x) : UInt32(truncatingIfNeeded: x)
}
func __Int32_init(bitPattern x: UInt32) -> Int32 {
    return Int32(truncatingIfNeeded: x)
}
func __UInt32_init(bitPattern x: Int32) -> UInt32 {
    return UInt32(truncatingIfNeeded: x)
}
func __Int32_init<S: FixedWidthInteger>(exactly x: S) -> Int32? {
    let y = Int32(truncatingIfNeeded: x)
    return (y < 0) == (x < 0) && S(truncatingIfNeeded: y) == x ? y : nil
}
func __Int32_init_exact(_ x: Double) -> Int32? {
    if !(x >= -2147483648.0 && x < 2147483648.0) {
        return nil
    }
    let y = Int32(x)
    return Double(y) == x ? y : nil
}
func __Int64_get_magnitude(_ x: Int64) -> UInt64 {
    return x < 0 ? 0 &- UInt64(truncatingIfNeeded: x) : UInt64(truncatingIfNeeded: x)
}
func __Int64_init(bitPattern x: UInt64) -> Int64 {
    return Int64(truncatingIfNeeded: x)
}
func __UInt64_init(bitPattern x: Int64) -> UInt64 {
    return UInt64(truncatingIfNeeded: x)
}
func __Int64_init<S: FixedWidthInteger>(exactly x: S) -> Int64? {
    let y = Int64(truncatingIfNeeded: x)
    return (y < 0) == (x < 0) && S(truncatingIfNeeded: y) == x ? y : nil
}
func __Int64_init_exact(_ x: Double) -> Int64? {
    if !(x >= -9223372036854775808.0 && x < 9223372036854775808.0) {
        return nil
    }
    let y = Int64(x)
    return Double(y) == x ? y : nil
}
func __UInt_get_magnitude(_ x: UInt) -> UInt {
    return x
}
func __UInt_init<S: FixedWidthInteger>(exactly x: S) -> UInt? {
    let y = UInt(truncatingIfNeeded: x)
    return (y < 0) == (x < 0) && S(truncatingIfNeeded: y) == x ? y : nil
}
func __UInt_init_exact(_ x: Double) -> UInt? {
    if !(x >= 0.0 && x < 18446744073709551616.0) {
        return nil
    }
    let y = UInt(x)
    return Double(y) == x ? y : nil
}
func __UInt8_get_magnitude(_ x: UInt8) -> UInt8 {
    return x
}
func __UInt8_init<S: FixedWidthInteger>(exactly x: S) -> UInt8? {
    let y = UInt8(truncatingIfNeeded: x)
    return (y < 0) == (x < 0) && S(truncatingIfNeeded: y) == x ? y : nil
}
func __UInt8_init_exact(_ x: Double) -> UInt8? {
    if !(x >= 0.0 && x < 256.0) {
        return nil
    }
    let y = UInt8(x)
    return Double(y) == x ? y : nil
}
func __UInt16_get_magnitude(_ x: UInt16) -> UInt16 {
    return x
}
func __UInt16_init<S: FixedWidthInteger>(exactly x: S) -> UInt16? {
    let y = UInt16(truncatingIfNeeded: x)
    return (y < 0) == (x < 0) && S(truncatingIfNeeded: y) == x ? y : nil
}
func __UInt16_init_exact(_ x: Double) -> UInt16? {
    if !(x >= 0.0 && x < 65536.0) {
        return nil
    }
    let y = UInt16(x)
    return Double(y) == x ? y : nil
}
func __UInt32_get_magnitude(_ x: UInt32) -> UInt32 {
    return x
}
func __UInt32_init<S: FixedWidthInteger>(exactly x: S) -> UInt32? {
    let y = UInt32(truncatingIfNeeded: x)
    return (y < 0) == (x < 0) && S(truncatingIfNeeded: y) == x ? y : nil
}
func __UInt32_init_exact(_ x: Double) -> UInt32? {
    if !(x >= 0.0 && x < 4294967296.0) {
        return nil
    }
    let y = UInt32(x)
    return Double(y) == x ? y : nil
}
func __UInt64_get_magnitude(_ x: UInt64) -> UInt64 {
    return x
}
func __UInt64_init<S: FixedWidthInteger>(exactly x: S) -> UInt64? {
    let y = UInt64(truncatingIfNeeded: x)
    return (y < 0) == (x < 0) && S(truncatingIfNeeded: y) == x ? y : nil
}
func __UInt64_init_exact(_ x: Double) -> UInt64? {
    if !(x >= 0.0 && x < 18446744073709551616.0) {
        return nil
    }
    let y = UInt64(x)
    return Double(y) == x ? y : nil
}
func __Float_init(bitPattern x: UInt32) -> Float {
    // The same fields in a `Double`.
    let sign = UInt64(x >> 31) << 63
    let exponent = (x >> 23) & 255
    let fraction = UInt64(x & 8388607)
    if exponent == 255 {
        return Float(Double(bitPattern: sign | 9218868437227405312 | (fraction << 29)))
    }
    if exponent == 0 {
        let small = Double(fraction) * Double(bitPattern: 3936146074321813504)
        return Float(sign == 0 ? small : -small)
    }
    return Float(Double(bitPattern: sign | ((UInt64(exponent) + 896) << 52) | (fraction << 29)))
}
func __Float_get_bitPattern(_ x: Float) -> UInt32 {
    let bits = Double(x).bitPattern
    let sign = UInt32(bits >> 63) << 31
    let exponent = Int((bits >> 52) & 2047)
    let fraction = bits & 4503599627370495
    if exponent == 2047 {
        return sign | 2139095040 | UInt32(fraction >> 29)
    }
    if exponent > 896 {
        return sign | (UInt32(exponent - 896) << 23) | UInt32(fraction >> 29)
    }
    if exponent == 0 {
        return sign
    }
    // Too small for the usual form.
    return sign | UInt32((fraction | 4503599627370496) >> UInt64(926 - exponent))
}
func __Float_get_isNaN(_ x: Float) -> Bool {
    return x != x
}
func __Float_get_isInfinite(_ x: Float) -> Bool {
    return x == Float.infinity || x == -Float.infinity
}
func __Float_get_isFinite(_ x: Float) -> Bool {
    return x - x == 0
}
func __Float_get_isZero(_ x: Float) -> Bool {
    return x == 0
}
func __Float_get_magnitude(_ x: Float) -> Float {
    return Float(Double(x).magnitude)
}
func __Float_get_sign(_ x: Float) -> FloatingPointSign {
    return Double(x).sign
}
func __Float_squareRoot(_ x: Float) -> Float {
    return Float(Double(x).squareRoot())
}
func __Float_rounded(_ x: Float, _ rule: FloatingPointRoundingRule = .toNearestOrAwayFromZero) -> Float {
    return Float(Double(x).rounded(rule))
}
func __Float_truncatingRemainder(_ x: Float, dividingBy y: Float) -> Float {
    return Float(Double(x).truncatingRemainder(dividingBy: Double(y)))
}
func __Double_get_isNormal(_ x: Double) -> Bool {
    let exponent = (x.bitPattern >> 52) & 2047
    return exponent > 0 && exponent < 2047
}
func __Double_get_isSubnormal(_ x: Double) -> Bool {
    return x != 0 && (x.bitPattern >> 52) & 2047 == 0
}
func __Double_get_nextUp(_ x: Double) -> Double {
    if x.isNaN || x == Double.infinity {
        return x
    }
    if x == 0 {
        return Double.leastNonzeroMagnitude
    }
    return Double(bitPattern: x > 0 ? x.bitPattern + 1 : x.bitPattern - 1)
}
func __Double_get_nextDown(_ x: Double) -> Double {
    return -__Double_get_nextUp(-x)
}
func __Double_get_ulp(_ x: Double) -> Double {
    let y = x.magnitude
    if !(y.isFinite) {
        return Double.nan
    }
    return y == Double.greatestFiniteMagnitude ? y - __Double_get_nextDown(y) : __Double_get_nextUp(y) - y
}
func __Double_get_exponent(_ x: Double) -> Int {
    if x == 0 {
        return Int.min
    }
    if !x.isFinite {
        return Int.max
    }
    let exponent = Int((x.bitPattern >> 52) & 2047)
    if exponent > 0 {
        return exponent - 1023
    }
    return -1011 - (x.bitPattern & 4503599627370495).leadingZeroBitCount
}
func __Double_get_significand(_ x: Double) -> Double {
    if x == 0 || !x.isFinite {
        return x.magnitude
    }
    var bits = x.bitPattern & 4503599627370495
    if (x.bitPattern >> 52) & 2047 == 0 {
        bits = (bits << UInt64(bits.leadingZeroBitCount - 11)) & 4503599627370495
    }
    return Double(bitPattern: bits | 4607182418800017408)
}
func __Double_isEqual(_ x: Double, to y: Double) -> Bool {
    return x == y
}
func __Double_isLess(_ x: Double, than y: Double) -> Bool {
    return x < y
}
func __Double_isLessThanOrEqualTo(_ x: Double, _ y: Double) -> Bool {
    return x <= y
}
func __Double_advanced(_ x: Double, by n: Double) -> Double {
    return x + n
}
func __Double_distance(_ x: Double, to y: Double) -> Double {
    return y - x
}
func __Double_init<S: FixedWidthInteger>(exactly x: S) -> Double? {
    let y = Double(x)
    return S(exactly: y) == x ? y : nil
}
func __Double_init(sign: FloatingPointSign, exponent: Int, significand: Double) -> Double {
    var y = sign == .minus ? -significand : significand
    var n = exponent
    while n > 1023 && y.isFinite && y != 0 {
        y *= 8.98846567431158e+307
        n -= 1023
    }
    while n < -1022 && y != 0 {
        y *= 2.2250738585072014e-308
        n += 1022
    }
    return n > 1023 || n < -1022 ? y : y * Double(bitPattern: UInt64(n + 1023) << 52)
}
func __Float_init<S: FixedWidthInteger>(exactly x: S) -> Float? {
    let y = Float(x)
    return S(exactly: Double(y)) == x ? y : nil
}
func __Double_init_exact(_ x: Double) -> Double? {
    return x.isNaN ? nil : x
}
func __Float_init_exact(_ x: Double) -> Float? {
    let y = Float(x)
    return Double(y) == x ? y : nil
}
func __Double_negate(_ x: inout Double) {
    x = -x
}
func __Double_formSquareRoot(_ x: inout Double) {
    x = x.squareRoot()
}
func __Double_round(_ x: inout Double, _ rule: FloatingPointRoundingRule = .toNearestOrAwayFromZero) {
    x = x.rounded(rule)
}
func __Double_formTruncatingRemainder(_ x: inout Double, dividingBy y: Double) {
    x = x.truncatingRemainder(dividingBy: y)
}
func __Double_remainder(_ x: Double, dividingBy y: Double) -> Double {
    if !y.isFinite {
        return y == y && x.isFinite ? x : Double.nan
    }
    let b = y.magnitude
    var a = x.magnitude
    if b <= Double.greatestFiniteMagnitude / 2 {
        a = a.truncatingRemainder(dividingBy: b + b)
    }
    // (`a - b / 2` might not be exact.)
    if a > b - a {
        a -= b
        if a >= b - a {
            a -= b
        }
    }
    return x.sign == .minus ? -a : a
}
func __Double_formRemainder(_ x: inout Double, dividingBy y: Double) {
    x = x.remainder(dividingBy: y)
}
func __Float_negate(_ x: inout Float) {
    x = -x
}
func __Float_formSquareRoot(_ x: inout Float) {
    x = x.squareRoot()
}
func __Float_round(_ x: inout Float, _ rule: FloatingPointRoundingRule = .toNearestOrAwayFromZero) {
    x = x.rounded(rule)
}
func __Float_formTruncatingRemainder(_ x: inout Float, dividingBy y: Float) {
    x = x.truncatingRemainder(dividingBy: y)
}
func __Float_remainder(_ x: Float, dividingBy y: Float) -> Float {
    if !y.isFinite {
        return y == y && x.isFinite ? x : Float.nan
    }
    let b = y.magnitude
    var a = x.magnitude
    if b <= Float.greatestFiniteMagnitude / 2 {
        a = a.truncatingRemainder(dividingBy: b + b)
    }
    // (`a - b / 2` might not be exact.)
    if a > b - a {
        a -= b
        if a >= b - a {
            a -= b
        }
    }
    return x.sign == .minus ? -a : a
}
func __Float_formRemainder(_ x: inout Float, dividingBy y: Float) {
    x = x.remainder(dividingBy: y)
}
func __Float_advanced(_ x: Float, by n: Float) -> Float {
    return x + n
}
func __Float_distance(_ x: Float, to y: Float) -> Float {
    return y - x
}
func __Float_isLess(_ x: Float, than y: Float) -> Bool {
    return x < y
}
func __Integer_negate<T: FixedWidthInteger & SignedInteger>(_ x: inout T) {
    x = 0 - x
}
