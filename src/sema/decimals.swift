// Foundation's `Decimal`, `NSNumber` and `NumberFormatter`, for programs that
// name one (`DECIMAL_NAMES` in more.rs, `decimalNames` in the port).

// Whole numbers of any size, as digits to the base 1,000,000,000, the lowest
// first and the highest not 0.
struct __Whole: Hashable, Sendable {
    var parts: [Int] = []
    init() {}
    init(_ n: UInt64) {
        var rest = n
        while rest > 0 {
            parts.append(Int(rest % 1_000_000_000))
            rest /= 1_000_000_000
        }
    }
    init(digits: [UInt8]) {
        var end = digits.count
        while end > 0 {
            var n = 0
            for i in max(0, end - 9)..<end {
                n = n * 10 + Int(digits[i])
            }
            parts.append(n)
            end -= 9
        }
        trim()
    }
    mutating func trim() {
        while let last = parts.last, last == 0 {
            parts.removeLast()
        }
    }
    var isZero: Bool {
        return parts.isEmpty
    }
    var text: String {
        guard let last = parts.last else {
            return "0"
        }
        var out = String(last)
        for i in (0..<parts.count - 1).reversed() {
            let digits = String(parts[i])
            out += String(repeating: "0", count: 9 - digits.count) + digits
        }
        return out
    }
    func compared(_ other: __Whole) -> Int {
        if parts.count != other.parts.count {
            return parts.count < other.parts.count ? -1 : 1
        }
        for i in (0..<parts.count).reversed() where parts[i] != other.parts[i] {
            return parts[i] < other.parts[i] ? -1 : 1
        }
        return 0
    }
    func plus(_ other: __Whole) -> __Whole {
        var out = __Whole()
        var carry = 0
        for i in 0..<max(parts.count, other.parts.count) {
            let n = (i < parts.count ? parts[i] : 0) + (i < other.parts.count ? other.parts[i] : 0) + carry
            out.parts.append(n % 1_000_000_000)
            carry = n / 1_000_000_000
        }
        if carry > 0 {
            out.parts.append(carry)
        }
        return out
    }
    // Without a smaller one.
    func minus(_ other: __Whole) -> __Whole {
        var out = self
        var borrow = 0
        for i in 0..<parts.count {
            var n = parts[i] - borrow - (i < other.parts.count ? other.parts[i] : 0)
            borrow = n < 0 ? 1 : 0
            n += borrow * 1_000_000_000
            out.parts[i] = n
        }
        out.trim()
        return out
    }
    func times(_ other: __Whole) -> __Whole {
        var out = __Whole()
        out.parts = [Int](repeating: 0, count: parts.count + other.parts.count)
        for i in 0..<parts.count {
            var carry = 0
            for j in 0..<other.parts.count {
                let n = parts[i] * other.parts[j] + out.parts[i + j] + carry
                out.parts[i + j] = n % 1_000_000_000
                carry = n / 1_000_000_000
            }
            out.parts[i + other.parts.count] = carry
        }
        out.trim()
        return out
    }
    func scaled(_ zeros: Int) -> __Whole {
        var out = self
        var left = zeros
        while left > 0 {
            var by: UInt64 = 1
            for _ in 0..<min(left, 9) {
                by *= 10
            }
            out = out.times(__Whole(by))
            left -= 9
        }
        return out
    }
}

struct Decimal: SignedNumeric, Comparable, Hashable, CustomStringConvertible, ExpressibleByFloatLiteral, Sendable {
    typealias Magnitude = Decimal
    enum RoundingMode {
        case plain, down, up, bankers
    }
    let __negative: Bool
    let __digits: __Whole
    let exponent: Int
    let isNaN: Bool

    // With at most 38 digits, and none of them a 0 at the end.
    init(__negative: Bool, _ digits: __Whole, _ exponent: Int) {
        let text = digits.text
        var all = [UInt8]()
        for c in text.utf8 {
            all.append(c - 48)
        }
        var e = exponent
        if all.count > 38 {
            let up = all[38] >= 5
            e += all.count - 38
            all.removeSubrange(38..<all.count)
            if up {
                var i = 37
                while i >= 0 && all[i] == 9 {
                    all[i] = 0
                    i -= 1
                }
                if i >= 0 {
                    all[i] += 1
                } else {
                    all.insert(1, at: 0)
                }
            }
        }
        while let last = all.last, last == 0, all.count > 1 {
            all.removeLast()
            e += 1
        }
        __digits = __Whole(digits: all)
        self.__negative = __negative && !__digits.isZero
        self.exponent = __digits.isZero ? 0 : e
        isNaN = false
    }
    init(__nan: Bool) {
        __negative = false
        __digits = __Whole()
        exponent = 0
        isNaN = true
    }
    init() {
        self.init(__negative: false, __Whole(), 0)
    }
    init(_ value: Int) {
        self.init(__negative: value < 0, __Whole(UInt64(value.magnitude)), 0)
    }
    init(_ value: UInt64) {
        self.init(__negative: false, __Whole(value), 0)
    }
    init(_ value: Double) {
        if value.isNaN || value.isInfinite {
            self.init(__nan: true)
            return
        }
        if value == 0 {
            self.init()
            return
        }
        // As many digits as fit into 64 bits.
        let most = 18446744073709551615.0
        var v = value < 0 ? -value : value
        var e = 0
        while v < most {
            v *= 10
            e -= 1
        }
        while v >= most {
            v /= 10
            e += 1
        }
        self.init(__negative: value < 0, __Whole(UInt64(v)), e)
    }
    init(integerLiteral value: Int) {
        self.init(value)
    }
    init(floatLiteral value: Double) {
        self.init(value)
    }
    init?(string: String, locale: Locale? = nil) {
        var digits: [UInt8] = []
        var e = 0
        var point = false
        var negative = false
        let all = Array(string.utf8)
        var i = 0
        if i < all.count && (all[i] == 45 || all[i] == 43) {
            negative = all[i] == 45
            i += 1
        }
        while i < all.count {
            let c = all[i]
            if c >= 48 && c <= 57 {
                digits.append(c - 48)
                e -= point ? 1 : 0
            } else if c == 46 && !point {
                point = true
            } else {
                break
            }
            i += 1
        }
        if digits.isEmpty {
            return nil
        }
        if i < all.count && (all[i] == 101 || all[i] == 69) {
            i += 1
            var sign = 1
            if i < all.count && (all[i] == 45 || all[i] == 43) {
                sign = all[i] == 45 ? -1 : 1
                i += 1
            }
            var n = 0
            while i < all.count && all[i] >= 48 && all[i] <= 57 {
                n = n * 10 + Int(all[i]) - 48
                i += 1
            }
            e += sign * n
        }
        self.init(__negative: negative, __Whole(digits: digits), e)
    }
    static var zero: Decimal {
        return Decimal()
    }
    static var nan: Decimal {
        return Decimal(__nan: true)
    }
    static var pi: Decimal {
        return Decimal(string: "3.14159265358979323846264338327950288419")!
    }
    var isZero: Bool {
        return __digits.isZero && !isNaN
    }
    var isSignMinus: Bool {
        return __negative
    }
    var sign: FloatingPointSign {
        return __negative ? .minus : .plus
    }
    var magnitude: Decimal {
        return isNaN ? self : Decimal(__negative: false, __digits, exponent)
    }
    var significand: Decimal {
        return isNaN ? self : Decimal(__negative: false, __digits, 0)
    }
    // The digits, as if the exponent were `e`.
    func __at(_ e: Int) -> __Whole {
        return __digits.scaled(exponent - e)
    }
    static func + (a: Decimal, b: Decimal) -> Decimal {
        if a.isNaN || b.isNaN {
            return nan
        }
        let e = min(a.exponent, b.exponent)
        let (x, y) = (a.__at(e), b.__at(e))
        if a.__negative == b.__negative {
            return Decimal(__negative: a.__negative, x.plus(y), e)
        }
        if x.compared(y) >= 0 {
            return Decimal(__negative: a.__negative, x.minus(y), e)
        }
        return Decimal(__negative: b.__negative, y.minus(x), e)
    }
    static func - (a: Decimal, b: Decimal) -> Decimal {
        return a + b.__negated
    }
    static prefix func - (a: Decimal) -> Decimal {
        return a.__negated
    }
    var __negated: Decimal {
        return isNaN ? self : Decimal(__negative: !__negative, __digits, exponent)
    }
    static func * (a: Decimal, b: Decimal) -> Decimal {
        if a.isNaN || b.isNaN {
            return nan
        }
        return Decimal(__negative: a.__negative != b.__negative, a.__digits.times(b.__digits), a.exponent + b.exponent)
    }
    static func / (a: Decimal, b: Decimal) -> Decimal {
        if a.isNaN || b.isNaN || b.isZero {
            return nan
        }
        // Digit by digit, one more than are kept.
        var rest = __Whole()
        var out: [UInt8] = []
        var e = a.exponent - b.exponent
        var left = Array(a.__digits.text.utf8)
        left.reverse()
        while !left.isEmpty || (!rest.isZero && out.count < 40) {
            rest = rest.scaled(1)
            if let next = left.popLast() {
                rest = rest.plus(__Whole(UInt64(next - 48)))
            } else {
                e -= 1
            }
            var digit: UInt8 = 0
            while rest.compared(b.__digits) >= 0 {
                rest = rest.minus(b.__digits)
                digit += 1
            }
            if digit != 0 || !out.isEmpty {
                out.append(digit)
            }
        }
        return Decimal(__negative: a.__negative != b.__negative, __Whole(digits: out), e)
    }
    static func += (a: inout Decimal, b: Decimal) {
        a = a + b
    }
    static func -= (a: inout Decimal, b: Decimal) {
        a = a - b
    }
    static func *= (a: inout Decimal, b: Decimal) {
        a = a * b
    }
    static func /= (a: inout Decimal, b: Decimal) {
        a = a / b
    }
    static func < (a: Decimal, b: Decimal) -> Bool {
        if a.isNaN || b.isNaN {
            return a.isNaN && !b.isNaN
        }
        return (a - b).__negative
    }
    static func == (a: Decimal, b: Decimal) -> Bool {
        return a.isNaN == b.isNaN && a.__negative == b.__negative && a.exponent == b.exponent && a.__digits == b.__digits
    }
    func hash(into hasher: inout Hasher) {
        hasher.combine(__negative)
        hasher.combine(exponent)
        hasher.combine(__digits)
    }
    // With `scale` digits after the point.
    func __rounded(_ scale: Int, _ mode: Decimal.RoundingMode) -> Decimal {
        if isNaN || -exponent <= scale {
            return self
        }
        var all = Array(__digits.text.utf8)
        let cut = all.count - (-exponent - scale)
        let gone = cut >= 0 ? Array(all[cut...]) : [48, 49]
        all = cut > 0 ? Array(all[..<cut]) : []
        var up = false
        switch mode {
        case .plain: up = gone[0] >= 53
        case .down: up = __negative
        case .up: up = !__negative
        case .bankers:
            let half = gone[0] == 53 && !gone.dropFirst().contains(where: { $0 != 48 })
            up = half ? !all.isEmpty && all[all.count - 1] % 2 == 1 : gone[0] >= 53
        }
        var kept: [UInt8] = []
        for c in all {
            kept.append(c - 48)
        }
        var whole = __Whole(digits: kept)
        if up {
            whole = whole.plus(__Whole(1))
        }
        return Decimal(__negative: __negative, whole, -scale)
    }
    // The digits before the point, and those after it.
    var __split: (String, String) {
        let digits = __digits.text
        if exponent >= 0 {
            return (digits + String(repeating: "0", count: __digits.isZero ? 0 : exponent), "")
        }
        let zeros = String(repeating: "0", count: max(0, 1 - exponent - digits.count))
        let all = Array(zeros + digits)
        let point = all.count + exponent
        return (String(all[..<point]), String(all[point...]))
    }
    var description: String {
        if isNaN {
            return "NaN"
        }
        let (whole, part) = __split
        return (__negative ? "-" : "") + whole + (part.isEmpty ? "" : "." + part)
    }
    var __double: Double {
        return isNaN ? Double.nan : Double(description)!
    }
}
func pow(_ x: Decimal, _ y: Int) -> Decimal {
    var out = Decimal(1)
    for _ in 0..<(y < 0 ? -y : y) {
        out = out * x
    }
    return y < 0 ? Decimal(1) / out : out
}
// (These are pointers in Foundation.)
func NSDecimalRound(_ result: inout Decimal, _ number: inout Decimal, _ scale: Int, _ mode: Decimal.RoundingMode) {
    result = number.__rounded(scale, mode)
}

func __tsFormatArg(_ value: NSNumber) -> __FormatArg { return .string(value.description) }
struct NSNumber: ExpressibleByFloatLiteral, ExpressibleByIntegerLiteral, ExpressibleByBooleanLiteral, CustomStringConvertible,
    Equatable
{
    let decimalValue: Decimal
    let doubleValue: Double
    let __isDouble: Bool
    init(decimal: Decimal) {
        decimalValue = decimal
        doubleValue = decimal.__double
        __isDouble = false
    }
    init(string: String) {
        decimalValue = Decimal(string: string) ?? Decimal.nan
        doubleValue = decimalValue.__double
        __isDouble = false
    }
    init(value: Int) {
        decimalValue = Decimal(value)
        doubleValue = Double(value)
        __isDouble = false
    }
    init(value: Double) {
        decimalValue = value.isFinite ? Decimal(string: "\(value)")! : Decimal.nan
        doubleValue = value
        __isDouble = true
    }
    init(value: Bool) {
        decimalValue = Decimal(value ? 1 : 0)
        doubleValue = value ? 1 : 0
        __isDouble = false
    }
    init(floatLiteral value: Double) {
        decimalValue = Decimal(string: "\(value)")!
        doubleValue = value
        __isDouble = true
    }
    init(integerLiteral value: Int) {
        decimalValue = Decimal(value)
        doubleValue = Double(value)
        __isDouble = false
    }
    init(booleanLiteral value: Bool) {
        decimalValue = Decimal(value ? 1 : 0)
        doubleValue = value ? 1 : 0
        __isDouble = false
    }
    var intValue: Int {
        return Int(doubleValue)
    }
    var boolValue: Bool {
        return doubleValue != 0
    }
    var floatValue: Float {
        return Float(doubleValue)
    }
    var stringValue: String {
        return decimalValue.description
    }
    var description: String {
        return decimalValue.description
    }
    static func == (a: NSNumber, b: NSNumber) -> Bool {
        return a.doubleValue == b.doubleValue
    }
}
struct NSDecimalNumber: CustomStringConvertible, Hashable {
    let decimalValue: Decimal
    init(decimal: Decimal) {
        decimalValue = decimal
    }
    init(string: String) {
        decimalValue = Decimal(string: string) ?? Decimal.nan
    }
    init(value: Int) {
        decimalValue = Decimal(value)
    }
    init(value: Double) {
        decimalValue = NSNumber(value: value).decimalValue
    }
    var doubleValue: Double {
        return decimalValue.__double
    }
    var intValue: Int {
        return Int(doubleValue)
    }
    var stringValue: String {
        return decimalValue.description
    }
    var description: String {
        return decimalValue.description
    }
}

class NumberFormatter {
    enum Style {
        case none, decimal, currency, percent
    }
    enum RoundingMode {
        case ceiling, floor, down, up, halfEven, halfDown, halfUp
    }
    var numberStyle = NumberFormatter.Style.none
    // What the program set itself, which holds whatever the style is.
    var __minimum: Int? = nil
    var __maximum: Int? = nil
    var __groups: Bool? = nil
    var __cents: Int {
        return ["JPY", "KRW", "VND"].contains(currencyCode!) ? 0 : 2
    }
    var minimumFractionDigits: Int {
        get {
            return __minimum ?? min(numberStyle == .currency ? __cents : 0, __maximum ?? 2)
        }
        set {
            __minimum = newValue
            if let most = __maximum, most < newValue {
                __maximum = newValue
            }
        }
    }
    var maximumFractionDigits: Int {
        get {
            let usual = numberStyle == .currency ? __cents : numberStyle == .decimal ? 3 : 0
            return __maximum ?? max(usual, __minimum ?? 0)
        }
        set {
            __maximum = newValue
            if let least = __minimum, least > newValue {
                __minimum = newValue
            }
        }
    }
    var usesGroupingSeparator: Bool {
        get {
            return __groups ?? (numberStyle != .none)
        }
        set {
            __groups = newValue
        }
    }
    var minimumIntegerDigits = 1
    var __group: String? = nil
    var groupingSeparator: String! {
        get { return __group ?? __places.group }
        set { __group = newValue }
    }
    var __point: String? = nil
    var decimalSeparator: String! {
        get { return __point ?? __places.point }
        set { __point = newValue }
    }
    var __currency: String? = nil
    var __symbol: String? = nil
    var currencyCode: String! {
        get {
            return __currency ?? __Locale_currency(__places.region)
        }
        set {
            __currency = newValue
        }
    }
    // (A code that has no sign stands apart.)
    var currencySymbol: String! {
        get {
            return __symbol ?? __Locale_money(currencyCode!, __places.region)
        }
        set {
            __symbol = newValue
        }
    }
    var __places: __LocaleNumbers { return __Locale_numbers(locale!.identifier) }
    var positivePrefix: String! = ""
    var locale: Locale! = Locale(identifier: "en_US")
    var roundingMode = NumberFormatter.RoundingMode.halfEven
    init() {}
    static func localizedString(from number: NSNumber, number style: NumberFormatter.Style) -> String {
        let f = NumberFormatter()
        f.numberStyle = style
        return f.string(from: number) ?? ""
    }
    func string(from number: NSDecimalNumber) -> String? {
        return string(from: NSNumber(decimal: number.decimalValue))
    }
    func string(from number: NSNumber) -> String? {
        var value = number.decimalValue
        if value.isNaN {
            return "NaN"
        }
        if numberStyle == .percent {
            value = value * 100
        }
        let positive = value.magnitude
        let digits = maximumFractionDigits
        switch roundingMode {
        case .ceiling: value = value.__rounded(digits, .up).magnitude
        case .floor: value = value.__rounded(digits, .down).magnitude
        case .down: value = positive.__rounded(digits, .down)
        case .up: value = positive.__rounded(digits, .up)
        case .halfEven: value = positive.__rounded(digits, .bankers)
        case .halfUp: value = positive.__rounded(digits, .plain)
        case .halfDown:
            let low = positive.__rounded(digits, .down)
            let half = (positive - low) * pow(Decimal(10), digits)
            value = half > Decimal(string: "0.5")! ? positive.__rounded(digits, .up) : low
        }
        var (whole, part) = value.__split
        while part.count < minimumFractionDigits {
            part += "0"
        }
        while whole.count < minimumIntegerDigits {
            whole = "0" + whole
        }
        if minimumIntegerDigits == 0 && whole == "0" && !part.isEmpty {
            whole = ""
        }
        if usesGroupingSeparator {
            var places = __places
            places.group = groupingSeparator!
            whole = __tsGrouped(whole, places)
        }
        let sign = number.decimalValue.__negative ? "-" : positivePrefix!
        let text = whole + (part.isEmpty ? "" : decimalSeparator! + part)
        switch numberStyle {
        case .currency: return sign + __Locale_price(text, currencySymbol!, __places)
        case .percent: return sign + text + __places.percent
        default: return sign + text
        }
    }
    func number(from string: String) -> NSNumber? {
        var text = ""
        for c in string where String(c) != groupingSeparator! || !usesGroupingSeparator {
            text += String(c) == decimalSeparator! ? "." : String(c)
        }
        guard let value = Double(text) else {
            return nil
        }
        return value == value.rounded() && !text.contains(".") ? NSNumber(value: Int(value)) : NSNumber(value: value)
    }
}
func __tsDecimalText(_ x: Decimal, _ style: __NumberStyle) -> String {
    let p = style.__precision
    if x.isNaN || style.__notation != 0 || style.__step != nil || p != nil && p!.__significant {
        return __Double_formatted(Double("\(x)") ?? Double.nan, style)
    }
    let high = p == nil ? 15 : p!.__high
    let value = (style.__kind == 1 ? x * 100 : x).magnitude.__rounded(high, .bankers)
    let (whole, part) = value.__split
    let low = p == nil ? 0 : p!.__low
    return style.__text(x.__negative, whole, part + String(repeating: "0", count: max(low - part.count, 0)), low)
}
extension Decimal {
    func formatted() -> String { return __tsDecimalText(self, __NumberStyle()) }
    func formatted(_ style: __NumberStyle) -> String { return __tsDecimalText(self, style) }
}
