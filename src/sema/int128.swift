// `UInt128` and `Int128`, for the programs that name one.

struct UInt128: Hashable, Comparable, Sendable, ExpressibleByIntegerLiteral, CustomStringConvertible {
    var __high: UInt64
    var __low: UInt64

    init() {
        __high = 0
        __low = 0
    }
    init(__high: UInt64, __low: UInt64) {
        self.__high = __high
        self.__low = __low
    }
    init(integerLiteral value: Int) {
        precondition(value >= 0, "Negative value is not representable")
        __high = 0
        __low = UInt64(value)
    }
    init<T: BinaryInteger>(_ x: T) {
        precondition(x >= 0, "Negative value is not representable")
        __high = 0
        __low = UInt64(truncatingIfNeeded: x)
    }
    init(_ x: Int128) {
        precondition(!x.__isNegative, "Negative value is not representable")
        self = x.__bits
    }
    init(_ x: UInt128) { self = x }
    init(_ x: Double) {
        precondition(x > -1 && x < 340282366920938463463374607431768211456.0, "value is not representable")
        let high = (x / 18446744073709551616.0).rounded(.down)
        __high = UInt64(high)
        __low = UInt64(x - high * 18446744073709551616.0)
    }
    init<T: BinaryInteger>(truncatingIfNeeded x: T) {
        __high = x < 0 ? UInt64.max : 0
        __low = UInt64(truncatingIfNeeded: x)
    }
    init(truncatingIfNeeded x: Int128) { self = x.__bits }
    init(truncatingIfNeeded x: UInt128) { self = x }
    init(bitPattern x: Int128) { self = x.__bits }
    init<T: BinaryInteger>(clamping x: T) {
        __high = 0
        __low = x < 0 ? 0 : UInt64(truncatingIfNeeded: x)
    }
    init(clamping x: Int128) { self = x.__isNegative ? UInt128() : x.__bits }
    init?<T: BinaryInteger>(exactly x: T) {
        if x < 0 { return nil }
        __high = 0
        __low = UInt64(truncatingIfNeeded: x)
    }
    init?(exactly x: Int128) {
        if x.__isNegative { return nil }
        self = x.__bits
    }
    init?(_ text: String) { self.init(text, radix: 10) }
    init?(_ text: String, radix: Int) {
        guard let (negative, value) = __tsWide(text, radix), !negative || value == UInt128() else { return nil }
        self = value
    }

    static var min: UInt128 { UInt128() }
    static var max: UInt128 { UInt128(__high: UInt64.max, __low: UInt64.max) }
    static var zero: UInt128 { UInt128() }
    static var bitWidth: Int { 128 }
    static var isSigned: Bool { false }
    var bitWidth: Int { 128 }
    var magnitude: UInt128 { self }
    var description: String { __tsWideText(self, 10, false) }
    var leadingZeroBitCount: Int { __high == 0 ? 64 + __low.leadingZeroBitCount : __high.leadingZeroBitCount }
    var trailingZeroBitCount: Int { __low == 0 ? 64 + __high.trailingZeroBitCount : __low.trailingZeroBitCount }
    var nonzeroBitCount: Int { __high.nonzeroBitCount + __low.nonzeroBitCount }
    var byteSwapped: UInt128 { UInt128(__high: __low.byteSwapped, __low: __high.byteSwapped) }
    func signum() -> UInt128 { self == UInt128() ? 0 : 1 }
    func isMultiple(of other: UInt128) -> Bool {
        other == UInt128() ? self == other : (self % other) == UInt128()
    }

    static func < (a: UInt128, b: UInt128) -> Bool { a.__high == b.__high ? a.__low < b.__low : a.__high < b.__high }

    func addingReportingOverflow(_ b: UInt128) -> (partialValue: UInt128, overflow: Bool) {
        let low = __low.addingReportingOverflow(b.__low)
        let high = __high.addingReportingOverflow(b.__high)
        let all = high.partialValue.addingReportingOverflow(low.overflow ? 1 : 0)
        return (UInt128(__high: all.partialValue, __low: low.partialValue), high.overflow || all.overflow)
    }
    func subtractingReportingOverflow(_ b: UInt128) -> (partialValue: UInt128, overflow: Bool) {
        return (self &+ b.__negated, self < b)
    }
    func multipliedReportingOverflow(by b: UInt128) -> (partialValue: UInt128, overflow: Bool) {
        let low = __low.multipliedFullWidth(by: b.__low)
        let first = __high.multipliedReportingOverflow(by: b.__low)
        let second = __low.multipliedReportingOverflow(by: b.__high)
        let middle = first.partialValue.addingReportingOverflow(second.partialValue)
        let high = low.high.addingReportingOverflow(middle.partialValue)
        let tooBig = __high != 0 && b.__high != 0 || first.overflow || second.overflow
        return (UInt128(__high: high.partialValue, __low: low.low), tooBig || middle.overflow || high.overflow)
    }
    func multipliedFullWidth(by b: UInt128) -> (high: UInt128, low: UInt128) {
        func wide(_ x: UInt64, _ y: UInt64) -> UInt128 {
            let r = x.multipliedFullWidth(by: y)
            return UInt128(__high: r.high, __low: r.low)
        }
        func part(_ x: UInt64) -> UInt128 { UInt128(__high: 0, __low: x) }
        let low = wide(__low, b.__low)
        let first = wide(__high, b.__low)
        let second = wide(__low, b.__high)
        let middle = part(low.__high) &+ part(first.__low) &+ part(second.__low)
        let high = wide(__high, b.__high) &+ part(first.__high) &+ part(second.__high) &+ part(middle.__high)
        return (high, UInt128(__high: middle.__low, __low: low.__low))
    }
    func quotientAndRemainder(dividingBy b: UInt128) -> (quotient: UInt128, remainder: UInt128) {
        precondition(b != UInt128(), "Division by zero")
        if b.__high == 0 {
            let first = __high.quotientAndRemainder(dividingBy: b.__low)
            let second = b.__low.dividingFullWidth((first.remainder, __low))
            return (
                UInt128(__high: first.quotient, __low: second.quotient), UInt128(__high: 0, __low: second.remainder)
            )
        }
        // The quotient fits in 64 bits.
        var left = self
        var quotient: UInt64 = 0
        if left < b { return (UInt128(), left) }
        var shift = b.__high.leadingZeroBitCount - __high.leadingZeroBitCount
        var part = b.__left(UInt64(shift))
        while shift >= 0 {
            if part <= left {
                left = left &- part
                quotient |= 1 << UInt64(shift)
            }
            part = part.__right(1)
            shift -= 1
        }
        return (UInt128(__high: 0, __low: quotient), left)
    }
    func dividedReportingOverflow(by b: UInt128) -> (partialValue: UInt128, overflow: Bool) {
        b == UInt128() ? (self, true) : (self / b, false)
    }
    func remainderReportingOverflow(dividingBy b: UInt128) -> (partialValue: UInt128, overflow: Bool) {
        b == UInt128() ? (self, true) : (self % b, false)
    }

    static func + (a: UInt128, b: UInt128) -> UInt128 {
        let r = a.addingReportingOverflow(b)
        precondition(!r.overflow, "Arithmetic operation '+' overflows")
        return r.partialValue
    }
    static func &+ (a: UInt128, b: UInt128) -> UInt128 { a.addingReportingOverflow(b).partialValue }
    static func - (a: UInt128, b: UInt128) -> UInt128 {
        let r = a.subtractingReportingOverflow(b)
        precondition(!r.overflow, "Arithmetic operation '-' overflows")
        return r.partialValue
    }
    static func &- (a: UInt128, b: UInt128) -> UInt128 { a.subtractingReportingOverflow(b).partialValue }
    static func * (a: UInt128, b: UInt128) -> UInt128 {
        let r = a.multipliedReportingOverflow(by: b)
        precondition(!r.overflow, "Arithmetic operation '*' overflows")
        return r.partialValue
    }
    static func &* (a: UInt128, b: UInt128) -> UInt128 { a.multipliedReportingOverflow(by: b).partialValue }
    static func / (a: UInt128, b: UInt128) -> UInt128 { a.quotientAndRemainder(dividingBy: b).quotient }
    static func % (a: UInt128, b: UInt128) -> UInt128 { a.quotientAndRemainder(dividingBy: b).remainder }
    static func & (a: UInt128, b: UInt128) -> UInt128 { UInt128(__high: a.__high & b.__high, __low: a.__low & b.__low) }
    static func | (a: UInt128, b: UInt128) -> UInt128 { UInt128(__high: a.__high | b.__high, __low: a.__low | b.__low) }
    static func ^ (a: UInt128, b: UInt128) -> UInt128 { UInt128(__high: a.__high ^ b.__high, __low: a.__low ^ b.__low) }
    static prefix func ~ (a: UInt128) -> UInt128 { a.__inverted }
    var __inverted: UInt128 { UInt128(__high: ~__high, __low: ~__low) }
    // `0 &- self`
    var __negated: UInt128 { UInt128(__high: ~__high &+ (__low == 0 ? 1 : 0), __low: ~__low &+ 1) }
    func __left(_ n: UInt64) -> UInt128 {
        if n == 0 { return self }
        if n >= 64 { return UInt128(__high: __low << (n - 64), __low: 0) }
        return UInt128(__high: __high << n | __low >> (64 - n), __low: __low << n)
    }
    func __right(_ n: UInt64) -> UInt128 {
        if n == 0 { return self }
        if n >= 64 { return UInt128(__high: 0, __low: __high >> (n - 64)) }
        return UInt128(__high: __high >> n, __low: __low >> n | __high << (64 - n))
    }
    static func << <S: BinaryInteger>(a: UInt128, n: S) -> UInt128 {
        n < 0 ? a.__right(UInt64(n.magnitude)) : a.__left(UInt64(n))
    }
    static func >> <S: BinaryInteger>(a: UInt128, n: S) -> UInt128 {
        n < 0 ? a.__left(UInt64(n.magnitude)) : a.__right(UInt64(n))
    }
    static func &<< (a: UInt128, n: UInt128) -> UInt128 { a.__left(n.__low & 127) }
    static func &>> (a: UInt128, n: UInt128) -> UInt128 { a.__right(n.__low & 127) }
    static func += (a: inout UInt128, b: UInt128) { a = a + b }
    static func -= (a: inout UInt128, b: UInt128) { a = a - b }
    static func *= (a: inout UInt128, b: UInt128) { a = a * b }
    static func /= (a: inout UInt128, b: UInt128) { a = a / b }
    static func %= (a: inout UInt128, b: UInt128) { a = a % b }
    static func &= (a: inout UInt128, b: UInt128) { a = a & b }
    static func |= (a: inout UInt128, b: UInt128) { a = a | b }
    static func ^= (a: inout UInt128, b: UInt128) { a = a ^ b }
    static func <<= <S: BinaryInteger>(a: inout UInt128, n: S) { a = n < 0 ? a.__right(UInt64(n.magnitude)) : a.__left(UInt64(n)) }
    static func >>= <S: BinaryInteger>(a: inout UInt128, n: S) { a = n < 0 ? a.__left(UInt64(n.magnitude)) : a.__right(UInt64(n)) }
    func advanced(by n: Int) -> UInt128 { n < 0 ? self - UInt128(n.magnitude) : self + UInt128(n) }
    func distance(to other: UInt128) -> Int {
        other < self ? -Int((self - other).__low) : Int((other - self).__low)
    }
}

// The digits of `text`, with its sign.
func __tsWide(_ text: String, _ radix: Int) -> (Bool, UInt128)? {
    var digits = Array(text.utf8)
    let negative = digits.first == 45
    if negative || digits.first == 43 { digits.removeFirst() }
    if digits.isEmpty { return nil }
    var value = UInt128()
    let base = UInt128(__high: 0, __low: UInt64(radix))
    for d in digits {
        var digit = Int(d)
        if digit >= 48 && digit < 58 {
            digit -= 48
        } else if digit >= 97 && digit < 123 {
            digit -= 87
        } else if digit >= 65 && digit < 91 {
            digit -= 55
        } else {
            return nil
        }
        if digit >= radix { return nil }
        let more = value.multipliedReportingOverflow(by: base)
        let sum = more.partialValue.addingReportingOverflow(UInt128(__high: 0, __low: UInt64(digit)))
        if more.overflow || sum.overflow { return nil }
        value = sum.partialValue
    }
    return (negative, value)
}
func __tsWideText(_ x: UInt128, _ radix: Int, _ uppercase: Bool) -> String {
    if x.__high == 0 { return String(x.__low, radix: radix, uppercase: uppercase) }
    // The digits that fit in 64 bits at once.
    var count = 1
    var unit = UInt64(radix)
    while unit <= UInt64.max / UInt64(radix) {
        unit *= UInt64(radix)
        count += 1
    }
    let parts = x.quotientAndRemainder(dividingBy: UInt128(__high: 0, __low: unit))
    let low = String(parts.remainder.__low, radix: radix, uppercase: uppercase)
    return __tsWideText(parts.quotient, radix, uppercase) + String(repeating: "0", count: count - low.utf8.count) + low
}

struct Int128: Hashable, Comparable, Sendable, ExpressibleByIntegerLiteral, CustomStringConvertible {
    var __bits: UInt128

    init() { __bits = UInt128() }
    init(__bits: UInt128) { self.__bits = __bits }
    init(__high: UInt64, __low: UInt64) { __bits = UInt128(__high: __high, __low: __low) }
    init(integerLiteral value: Int) { __bits = UInt128(truncatingIfNeeded: value) }
    init<T: BinaryInteger>(_ x: T) { __bits = UInt128(truncatingIfNeeded: x) }
    init(_ x: UInt128) {
        precondition(x.__high >> 63 == 0, "Not enough bits to represent the passed value")
        __bits = x
    }
    init(_ x: Int128) { self = x }
    init(_ x: Double) {
        precondition(
            x >= -170141183460469231731687303715884105728.0 && x < 170141183460469231731687303715884105728.0,
            "value is not representable")
        let size = UInt128(x.magnitude)
        __bits = x < 0 ? size.__negated : size
    }
    init<T: BinaryInteger>(truncatingIfNeeded x: T) { __bits = UInt128(truncatingIfNeeded: x) }
    init(truncatingIfNeeded x: UInt128) { __bits = x }
    init(truncatingIfNeeded x: Int128) { self = x }
    init(bitPattern x: UInt128) { __bits = x }
    init<T: BinaryInteger>(clamping x: T) { __bits = UInt128(truncatingIfNeeded: x) }
    init(clamping x: UInt128) { self = x.__high >> 63 == 0 ? Int128(__bits: x) : Int128.max }
    init?<T: BinaryInteger>(exactly x: T) { __bits = UInt128(truncatingIfNeeded: x) }
    init?(exactly x: UInt128) {
        if x.__high >> 63 != 0 { return nil }
        __bits = x
    }
    init?(_ text: String) { self.init(text, radix: 10) }
    init?(_ text: String, radix: Int) {
        guard let (negative, value) = __tsWide(text, radix) else { return nil }
        let bits = negative ? value.__negated : value
        if value != UInt128() && (bits.__high >> 63 == 1) != negative { return nil }
        __bits = bits
    }

    static var min: Int128 { Int128(__bits: UInt128(__high: 1 << 63, __low: 0)) }
    static var max: Int128 { Int128(__bits: UInt128(__high: UInt64.max >> 1, __low: UInt64.max)) }
    static var zero: Int128 { Int128() }
    static var bitWidth: Int { 128 }
    static var isSigned: Bool { true }
    var __isNegative: Bool { __bits.__high >> 63 == 1 }
    var bitWidth: Int { 128 }
    var magnitude: UInt128 { __isNegative ? __bits.__negated : __bits }
    var description: String { (__isNegative ? "-" : "") + __tsWideText(magnitude, 10, false) }
    var leadingZeroBitCount: Int { __bits.leadingZeroBitCount }
    var trailingZeroBitCount: Int { __bits.trailingZeroBitCount }
    var nonzeroBitCount: Int { __bits.nonzeroBitCount }
    var byteSwapped: Int128 { Int128(__bits: __bits.byteSwapped) }
    func signum() -> Int128 { __isNegative ? -1 : __bits == UInt128() ? 0 : 1 }
    func isMultiple(of other: Int128) -> Bool { magnitude.isMultiple(of: other.magnitude) }

    static func < (a: Int128, b: Int128) -> Bool {
        a.__isNegative == b.__isNegative ? a.__bits < b.__bits : a.__isNegative
    }
    static prefix func - (a: Int128) -> Int128 { Int128() - a }
    mutating func negate() { self = Int128() - self }

    func addingReportingOverflow(_ b: Int128) -> (partialValue: Int128, overflow: Bool) {
        let sum = Int128(__bits: __bits.addingReportingOverflow(b.__bits).partialValue)
        return (sum, __isNegative == b.__isNegative && sum.__isNegative != __isNegative)
    }
    func subtractingReportingOverflow(_ b: Int128) -> (partialValue: Int128, overflow: Bool) {
        let left = Int128(__bits: __bits.subtractingReportingOverflow(b.__bits).partialValue)
        return (left, __isNegative != b.__isNegative && left.__isNegative != __isNegative)
    }
    func multipliedReportingOverflow(by b: Int128) -> (partialValue: Int128, overflow: Bool) {
        let size = magnitude.multipliedReportingOverflow(by: b.magnitude)
        let negative = __isNegative != b.__isNegative && size.partialValue != UInt128()
        let bits = negative ? size.partialValue.__negated : size.partialValue
        let product = Int128(__bits: bits)
        return (product, size.overflow || product.__isNegative != negative)
    }
    func quotientAndRemainder(dividingBy b: Int128) -> (quotient: Int128, remainder: Int128) {
        let r = magnitude.quotientAndRemainder(dividingBy: b.magnitude)
        precondition(
            r.quotient.__high >> 63 == 0 || __isNegative != b.__isNegative,
            "Division results in overflow")
        let quotient = Int128(__bits: r.quotient)
        let remainder = Int128(__bits: r.remainder)
        return (
            __isNegative != b.__isNegative ? Int128() &- quotient : quotient,
            __isNegative ? Int128() &- remainder : remainder
        )
    }
    func dividedReportingOverflow(by b: Int128) -> (partialValue: Int128, overflow: Bool) {
        b == Int128() || self == Int128.min && b == -1 ? (self, true) : (self / b, false)
    }
    func remainderReportingOverflow(dividingBy b: Int128) -> (partialValue: Int128, overflow: Bool) {
        if b == Int128() { return (self, true) }
        return self == Int128.min && b == -1 ? (Int128(), true) : (self % b, false)
    }

    static func + (a: Int128, b: Int128) -> Int128 {
        let r = a.addingReportingOverflow(b)
        precondition(!r.overflow, "Arithmetic operation '+' overflows")
        return r.partialValue
    }
    static func &+ (a: Int128, b: Int128) -> Int128 { a.addingReportingOverflow(b).partialValue }
    static func - (a: Int128, b: Int128) -> Int128 {
        let r = a.subtractingReportingOverflow(b)
        precondition(!r.overflow, "Arithmetic operation '-' overflows")
        return r.partialValue
    }
    static func &- (a: Int128, b: Int128) -> Int128 { a.subtractingReportingOverflow(b).partialValue }
    static func * (a: Int128, b: Int128) -> Int128 {
        let r = a.multipliedReportingOverflow(by: b)
        precondition(!r.overflow, "Arithmetic operation '*' overflows")
        return r.partialValue
    }
    static func &* (a: Int128, b: Int128) -> Int128 { a.multipliedReportingOverflow(by: b).partialValue }
    static func / (a: Int128, b: Int128) -> Int128 { a.quotientAndRemainder(dividingBy: b).quotient }
    static func % (a: Int128, b: Int128) -> Int128 { a.quotientAndRemainder(dividingBy: b).remainder }
    static func & (a: Int128, b: Int128) -> Int128 { Int128(__bits: a.__bits & b.__bits) }
    static func | (a: Int128, b: Int128) -> Int128 { Int128(__bits: a.__bits | b.__bits) }
    static func ^ (a: Int128, b: Int128) -> Int128 { Int128(__bits: a.__bits ^ b.__bits) }
    static prefix func ~ (a: Int128) -> Int128 { Int128(__bits: a.__bits.__inverted) }
    func __left(_ n: UInt64) -> Int128 { Int128(__bits: __bits.__left(n)) }
    func __right(_ n: UInt64) -> Int128 {
        Int128(__bits: __isNegative ? __bits.__inverted.__right(n).__inverted : __bits.__right(n))
    }
    static func << <S: BinaryInteger>(a: Int128, n: S) -> Int128 {
        n < 0 ? a.__right(UInt64(n.magnitude)) : a.__left(UInt64(n))
    }
    static func >> <S: BinaryInteger>(a: Int128, n: S) -> Int128 {
        n < 0 ? a.__left(UInt64(n.magnitude)) : a.__right(UInt64(n))
    }
    static func &<< (a: Int128, n: Int128) -> Int128 { a.__left(n.__bits.__low & 127) }
    static func &>> (a: Int128, n: Int128) -> Int128 { a.__right(n.__bits.__low & 127) }
    static func += (a: inout Int128, b: Int128) { a = a + b }
    static func -= (a: inout Int128, b: Int128) { a = a - b }
    static func *= (a: inout Int128, b: Int128) { a = a * b }
    static func /= (a: inout Int128, b: Int128) { a = a / b }
    static func %= (a: inout Int128, b: Int128) { a = a % b }
    static func &= (a: inout Int128, b: Int128) { a = a & b }
    static func |= (a: inout Int128, b: Int128) { a = a | b }
    static func ^= (a: inout Int128, b: Int128) { a = a ^ b }
    static func <<= <S: BinaryInteger>(a: inout Int128, n: S) { a = n < 0 ? a.__right(UInt64(n.magnitude)) : a.__left(UInt64(n)) }
    static func >>= <S: BinaryInteger>(a: inout Int128, n: S) { a = n < 0 ? a.__left(UInt64(n.magnitude)) : a.__right(UInt64(n)) }
    func advanced(by n: Int) -> Int128 { self + Int128(n) }
    func distance(to other: Int128) -> Int { Int(truncatingIfNeeded: (other - self).__bits.__low) }
}

func __tsWide_String(_ x: UInt128, radix: Int, uppercase: Bool = false) -> String { __tsWideText(x, radix, uppercase) }
func __tsWide_String(_ x: Int128, radix: Int, uppercase: Bool = false) -> String {
    (x < 0 ? "-" : "") + __tsWideText(x.magnitude, radix, uppercase)
}
func __tsWide_Double(_ x: UInt128) -> Double { Double(x.__high) * 18446744073709551616.0 + Double(x.__low) }
func __tsWide_Double(_ x: Int128) -> Double { x < 0 ? -__tsWide_Double(x.magnitude) : __tsWide_Double(x.magnitude) }
func __tsWide_Int(_ x: UInt128) -> Int {
    precondition(x.__high == 0 && x.__low <= UInt64(Int.max), "Not enough bits to represent the passed value")
    return Int(truncatingIfNeeded: x.__low)
}
func __tsWide_Int(truncatingIfNeeded x: UInt128) -> Int { Int(truncatingIfNeeded: x.__low) }
func __tsWide_Int(exactly x: UInt128) -> Int? { x.__high == 0 && x.__low <= UInt64(Int.max) ? Int(truncatingIfNeeded: x.__low) : nil }
func __tsWide_Int(clamping x: UInt128) -> Int { x.__high == 0 && x.__low <= UInt64(Int.max) ? Int(truncatingIfNeeded: x.__low) : Int.max }
func __tsWide_Int(_ x: Int128) -> Int {
    precondition(x >= Int128(Int.min) && x <= Int128(Int.max), "Not enough bits to represent the passed value")
    return Int(truncatingIfNeeded: x.__bits.__low)
}
func __tsWide_Int(truncatingIfNeeded x: Int128) -> Int { Int(truncatingIfNeeded: x.__bits.__low) }
func __tsWide_Int(exactly x: Int128) -> Int? { x >= Int128(Int.min) && x <= Int128(Int.max) ? Int(truncatingIfNeeded: x.__bits.__low) : nil }
func __tsWide_Int(clamping x: Int128) -> Int { x >= Int128(Int.min) && x <= Int128(Int.max) ? Int(truncatingIfNeeded: x.__bits.__low) : x < 0 ? Int.min : Int.max }
func __tsWide_Int8(_ x: UInt128) -> Int8 {
    precondition(x.__high == 0 && x.__low <= UInt64(Int8.max), "Not enough bits to represent the passed value")
    return Int8(truncatingIfNeeded: x.__low)
}
func __tsWide_Int8(truncatingIfNeeded x: UInt128) -> Int8 { Int8(truncatingIfNeeded: x.__low) }
func __tsWide_Int8(exactly x: UInt128) -> Int8? { x.__high == 0 && x.__low <= UInt64(Int8.max) ? Int8(truncatingIfNeeded: x.__low) : nil }
func __tsWide_Int8(clamping x: UInt128) -> Int8 { x.__high == 0 && x.__low <= UInt64(Int8.max) ? Int8(truncatingIfNeeded: x.__low) : Int8.max }
func __tsWide_Int8(_ x: Int128) -> Int8 {
    precondition(x >= Int128(Int8.min) && x <= Int128(Int8.max), "Not enough bits to represent the passed value")
    return Int8(truncatingIfNeeded: x.__bits.__low)
}
func __tsWide_Int8(truncatingIfNeeded x: Int128) -> Int8 { Int8(truncatingIfNeeded: x.__bits.__low) }
func __tsWide_Int8(exactly x: Int128) -> Int8? { x >= Int128(Int8.min) && x <= Int128(Int8.max) ? Int8(truncatingIfNeeded: x.__bits.__low) : nil }
func __tsWide_Int8(clamping x: Int128) -> Int8 { x >= Int128(Int8.min) && x <= Int128(Int8.max) ? Int8(truncatingIfNeeded: x.__bits.__low) : x < 0 ? Int8.min : Int8.max }
func __tsWide_Int16(_ x: UInt128) -> Int16 {
    precondition(x.__high == 0 && x.__low <= UInt64(Int16.max), "Not enough bits to represent the passed value")
    return Int16(truncatingIfNeeded: x.__low)
}
func __tsWide_Int16(truncatingIfNeeded x: UInt128) -> Int16 { Int16(truncatingIfNeeded: x.__low) }
func __tsWide_Int16(exactly x: UInt128) -> Int16? { x.__high == 0 && x.__low <= UInt64(Int16.max) ? Int16(truncatingIfNeeded: x.__low) : nil }
func __tsWide_Int16(clamping x: UInt128) -> Int16 { x.__high == 0 && x.__low <= UInt64(Int16.max) ? Int16(truncatingIfNeeded: x.__low) : Int16.max }
func __tsWide_Int16(_ x: Int128) -> Int16 {
    precondition(x >= Int128(Int16.min) && x <= Int128(Int16.max), "Not enough bits to represent the passed value")
    return Int16(truncatingIfNeeded: x.__bits.__low)
}
func __tsWide_Int16(truncatingIfNeeded x: Int128) -> Int16 { Int16(truncatingIfNeeded: x.__bits.__low) }
func __tsWide_Int16(exactly x: Int128) -> Int16? { x >= Int128(Int16.min) && x <= Int128(Int16.max) ? Int16(truncatingIfNeeded: x.__bits.__low) : nil }
func __tsWide_Int16(clamping x: Int128) -> Int16 { x >= Int128(Int16.min) && x <= Int128(Int16.max) ? Int16(truncatingIfNeeded: x.__bits.__low) : x < 0 ? Int16.min : Int16.max }
func __tsWide_Int32(_ x: UInt128) -> Int32 {
    precondition(x.__high == 0 && x.__low <= UInt64(Int32.max), "Not enough bits to represent the passed value")
    return Int32(truncatingIfNeeded: x.__low)
}
func __tsWide_Int32(truncatingIfNeeded x: UInt128) -> Int32 { Int32(truncatingIfNeeded: x.__low) }
func __tsWide_Int32(exactly x: UInt128) -> Int32? { x.__high == 0 && x.__low <= UInt64(Int32.max) ? Int32(truncatingIfNeeded: x.__low) : nil }
func __tsWide_Int32(clamping x: UInt128) -> Int32 { x.__high == 0 && x.__low <= UInt64(Int32.max) ? Int32(truncatingIfNeeded: x.__low) : Int32.max }
func __tsWide_Int32(_ x: Int128) -> Int32 {
    precondition(x >= Int128(Int32.min) && x <= Int128(Int32.max), "Not enough bits to represent the passed value")
    return Int32(truncatingIfNeeded: x.__bits.__low)
}
func __tsWide_Int32(truncatingIfNeeded x: Int128) -> Int32 { Int32(truncatingIfNeeded: x.__bits.__low) }
func __tsWide_Int32(exactly x: Int128) -> Int32? { x >= Int128(Int32.min) && x <= Int128(Int32.max) ? Int32(truncatingIfNeeded: x.__bits.__low) : nil }
func __tsWide_Int32(clamping x: Int128) -> Int32 { x >= Int128(Int32.min) && x <= Int128(Int32.max) ? Int32(truncatingIfNeeded: x.__bits.__low) : x < 0 ? Int32.min : Int32.max }
func __tsWide_Int64(_ x: UInt128) -> Int64 {
    precondition(x.__high == 0 && x.__low <= UInt64(Int64.max), "Not enough bits to represent the passed value")
    return Int64(truncatingIfNeeded: x.__low)
}
func __tsWide_Int64(truncatingIfNeeded x: UInt128) -> Int64 { Int64(truncatingIfNeeded: x.__low) }
func __tsWide_Int64(exactly x: UInt128) -> Int64? { x.__high == 0 && x.__low <= UInt64(Int64.max) ? Int64(truncatingIfNeeded: x.__low) : nil }
func __tsWide_Int64(clamping x: UInt128) -> Int64 { x.__high == 0 && x.__low <= UInt64(Int64.max) ? Int64(truncatingIfNeeded: x.__low) : Int64.max }
func __tsWide_Int64(_ x: Int128) -> Int64 {
    precondition(x >= Int128(Int64.min) && x <= Int128(Int64.max), "Not enough bits to represent the passed value")
    return Int64(truncatingIfNeeded: x.__bits.__low)
}
func __tsWide_Int64(truncatingIfNeeded x: Int128) -> Int64 { Int64(truncatingIfNeeded: x.__bits.__low) }
func __tsWide_Int64(exactly x: Int128) -> Int64? { x >= Int128(Int64.min) && x <= Int128(Int64.max) ? Int64(truncatingIfNeeded: x.__bits.__low) : nil }
func __tsWide_Int64(clamping x: Int128) -> Int64 { x >= Int128(Int64.min) && x <= Int128(Int64.max) ? Int64(truncatingIfNeeded: x.__bits.__low) : x < 0 ? Int64.min : Int64.max }
func __tsWide_UInt(_ x: UInt128) -> UInt {
    precondition(x.__high == 0 && x.__low <= UInt64(UInt.max), "Not enough bits to represent the passed value")
    return UInt(truncatingIfNeeded: x.__low)
}
func __tsWide_UInt(truncatingIfNeeded x: UInt128) -> UInt { UInt(truncatingIfNeeded: x.__low) }
func __tsWide_UInt(exactly x: UInt128) -> UInt? { x.__high == 0 && x.__low <= UInt64(UInt.max) ? UInt(truncatingIfNeeded: x.__low) : nil }
func __tsWide_UInt(clamping x: UInt128) -> UInt { x.__high == 0 && x.__low <= UInt64(UInt.max) ? UInt(truncatingIfNeeded: x.__low) : UInt.max }
func __tsWide_UInt(_ x: Int128) -> UInt {
    precondition(x >= Int128(UInt.min) && x <= Int128(UInt.max), "Not enough bits to represent the passed value")
    return UInt(truncatingIfNeeded: x.__bits.__low)
}
func __tsWide_UInt(truncatingIfNeeded x: Int128) -> UInt { UInt(truncatingIfNeeded: x.__bits.__low) }
func __tsWide_UInt(exactly x: Int128) -> UInt? { x >= Int128(UInt.min) && x <= Int128(UInt.max) ? UInt(truncatingIfNeeded: x.__bits.__low) : nil }
func __tsWide_UInt(clamping x: Int128) -> UInt { x >= Int128(UInt.min) && x <= Int128(UInt.max) ? UInt(truncatingIfNeeded: x.__bits.__low) : x < 0 ? UInt.min : UInt.max }
func __tsWide_UInt8(_ x: UInt128) -> UInt8 {
    precondition(x.__high == 0 && x.__low <= UInt64(UInt8.max), "Not enough bits to represent the passed value")
    return UInt8(truncatingIfNeeded: x.__low)
}
func __tsWide_UInt8(truncatingIfNeeded x: UInt128) -> UInt8 { UInt8(truncatingIfNeeded: x.__low) }
func __tsWide_UInt8(exactly x: UInt128) -> UInt8? { x.__high == 0 && x.__low <= UInt64(UInt8.max) ? UInt8(truncatingIfNeeded: x.__low) : nil }
func __tsWide_UInt8(clamping x: UInt128) -> UInt8 { x.__high == 0 && x.__low <= UInt64(UInt8.max) ? UInt8(truncatingIfNeeded: x.__low) : UInt8.max }
func __tsWide_UInt8(_ x: Int128) -> UInt8 {
    precondition(x >= Int128(UInt8.min) && x <= Int128(UInt8.max), "Not enough bits to represent the passed value")
    return UInt8(truncatingIfNeeded: x.__bits.__low)
}
func __tsWide_UInt8(truncatingIfNeeded x: Int128) -> UInt8 { UInt8(truncatingIfNeeded: x.__bits.__low) }
func __tsWide_UInt8(exactly x: Int128) -> UInt8? { x >= Int128(UInt8.min) && x <= Int128(UInt8.max) ? UInt8(truncatingIfNeeded: x.__bits.__low) : nil }
func __tsWide_UInt8(clamping x: Int128) -> UInt8 { x >= Int128(UInt8.min) && x <= Int128(UInt8.max) ? UInt8(truncatingIfNeeded: x.__bits.__low) : x < 0 ? UInt8.min : UInt8.max }
func __tsWide_UInt16(_ x: UInt128) -> UInt16 {
    precondition(x.__high == 0 && x.__low <= UInt64(UInt16.max), "Not enough bits to represent the passed value")
    return UInt16(truncatingIfNeeded: x.__low)
}
func __tsWide_UInt16(truncatingIfNeeded x: UInt128) -> UInt16 { UInt16(truncatingIfNeeded: x.__low) }
func __tsWide_UInt16(exactly x: UInt128) -> UInt16? { x.__high == 0 && x.__low <= UInt64(UInt16.max) ? UInt16(truncatingIfNeeded: x.__low) : nil }
func __tsWide_UInt16(clamping x: UInt128) -> UInt16 { x.__high == 0 && x.__low <= UInt64(UInt16.max) ? UInt16(truncatingIfNeeded: x.__low) : UInt16.max }
func __tsWide_UInt16(_ x: Int128) -> UInt16 {
    precondition(x >= Int128(UInt16.min) && x <= Int128(UInt16.max), "Not enough bits to represent the passed value")
    return UInt16(truncatingIfNeeded: x.__bits.__low)
}
func __tsWide_UInt16(truncatingIfNeeded x: Int128) -> UInt16 { UInt16(truncatingIfNeeded: x.__bits.__low) }
func __tsWide_UInt16(exactly x: Int128) -> UInt16? { x >= Int128(UInt16.min) && x <= Int128(UInt16.max) ? UInt16(truncatingIfNeeded: x.__bits.__low) : nil }
func __tsWide_UInt16(clamping x: Int128) -> UInt16 { x >= Int128(UInt16.min) && x <= Int128(UInt16.max) ? UInt16(truncatingIfNeeded: x.__bits.__low) : x < 0 ? UInt16.min : UInt16.max }
func __tsWide_UInt32(_ x: UInt128) -> UInt32 {
    precondition(x.__high == 0 && x.__low <= UInt64(UInt32.max), "Not enough bits to represent the passed value")
    return UInt32(truncatingIfNeeded: x.__low)
}
func __tsWide_UInt32(truncatingIfNeeded x: UInt128) -> UInt32 { UInt32(truncatingIfNeeded: x.__low) }
func __tsWide_UInt32(exactly x: UInt128) -> UInt32? { x.__high == 0 && x.__low <= UInt64(UInt32.max) ? UInt32(truncatingIfNeeded: x.__low) : nil }
func __tsWide_UInt32(clamping x: UInt128) -> UInt32 { x.__high == 0 && x.__low <= UInt64(UInt32.max) ? UInt32(truncatingIfNeeded: x.__low) : UInt32.max }
func __tsWide_UInt32(_ x: Int128) -> UInt32 {
    precondition(x >= Int128(UInt32.min) && x <= Int128(UInt32.max), "Not enough bits to represent the passed value")
    return UInt32(truncatingIfNeeded: x.__bits.__low)
}
func __tsWide_UInt32(truncatingIfNeeded x: Int128) -> UInt32 { UInt32(truncatingIfNeeded: x.__bits.__low) }
func __tsWide_UInt32(exactly x: Int128) -> UInt32? { x >= Int128(UInt32.min) && x <= Int128(UInt32.max) ? UInt32(truncatingIfNeeded: x.__bits.__low) : nil }
func __tsWide_UInt32(clamping x: Int128) -> UInt32 { x >= Int128(UInt32.min) && x <= Int128(UInt32.max) ? UInt32(truncatingIfNeeded: x.__bits.__low) : x < 0 ? UInt32.min : UInt32.max }
func __tsWide_UInt64(_ x: UInt128) -> UInt64 {
    precondition(x.__high == 0 && x.__low <= UInt64(UInt64.max), "Not enough bits to represent the passed value")
    return UInt64(truncatingIfNeeded: x.__low)
}
func __tsWide_UInt64(truncatingIfNeeded x: UInt128) -> UInt64 { UInt64(truncatingIfNeeded: x.__low) }
func __tsWide_UInt64(exactly x: UInt128) -> UInt64? { x.__high == 0 && x.__low <= UInt64(UInt64.max) ? UInt64(truncatingIfNeeded: x.__low) : nil }
func __tsWide_UInt64(clamping x: UInt128) -> UInt64 { x.__high == 0 && x.__low <= UInt64(UInt64.max) ? UInt64(truncatingIfNeeded: x.__low) : UInt64.max }
func __tsWide_UInt64(_ x: Int128) -> UInt64 {
    precondition(x >= Int128(UInt64.min) && x <= Int128(UInt64.max), "Not enough bits to represent the passed value")
    return UInt64(truncatingIfNeeded: x.__bits.__low)
}
func __tsWide_UInt64(truncatingIfNeeded x: Int128) -> UInt64 { UInt64(truncatingIfNeeded: x.__bits.__low) }
func __tsWide_UInt64(exactly x: Int128) -> UInt64? { x >= Int128(UInt64.min) && x <= Int128(UInt64.max) ? UInt64(truncatingIfNeeded: x.__bits.__low) : nil }
func __tsWide_UInt64(clamping x: Int128) -> UInt64 { x >= Int128(UInt64.min) && x <= Int128(UInt64.max) ? UInt64(truncatingIfNeeded: x.__bits.__low) : x < 0 ? UInt64.min : UInt64.max }
func __tsWide_abs(_ x: Int128) -> Int128 { x < 0 ? Int128() - x : x }
