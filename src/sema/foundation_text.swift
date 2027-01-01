// What Foundation adds to strings and errors: searching, comparing and
// messages. Languages and regular expressions are not supported.
protocol LocalizedError: Error {
    var errorDescription: String? { get }
    var failureReason: String? { get }
    var recoverySuggestion: String? { get }
    var helpAnchor: String? { get }
}
extension LocalizedError {
    var errorDescription: String? { return nil }
    var failureReason: String? { return nil }
    var recoverySuggestion: String? { return nil }
    var helpAnchor: String? { return nil }
}
extension Error {
    var localizedDescription: String {
        if let e = self as? any LocalizedError, let text = e.errorDescription {
            return text
        }
        return "The operation could not be completed. (\(__tsErrorType(self)) error 1.)"
    }
}
// (The error may have a member `type`.)
func __tsErrorType<E: Error>(_ e: E) -> String {
    return String(reflecting: type(of: e))
}
enum ComparisonResult: Int {
    case orderedAscending = -1
    case orderedSame
    case orderedDescending
}
struct __CompareOptions: OptionSet {
    let rawValue: UInt
    static let caseInsensitive = __CompareOptions(rawValue: 1)
    static let literal = __CompareOptions(rawValue: 2)
    static let backwards = __CompareOptions(rawValue: 4)
    static let anchored = __CompareOptions(rawValue: 8)
    static let numeric = __CompareOptions(rawValue: 64)
    static let diacriticInsensitive = __CompareOptions(rawValue: 128)
    static let widthInsensitive = __CompareOptions(rawValue: 256)
    static let forcedOrdering = __CompareOptions(rawValue: 512)
    static let regularExpression = __CompareOptions(rawValue: 1024)
}
func __tsFoldedCharacters(_ s: String, _ options: __CompareOptions) -> [Character] {
    let text = options.contains(.diacriticInsensitive) ? __tsWithoutMarks(s) : s
    return Array(options.contains(.caseInsensitive) ? __Text_lowercased(text) : text)
}
func __String_range(
    _ s: String, of text: String, options: __CompareOptions = [], range: Range<__StringIndex>? = nil
) -> Range<__StringIndex>? {
    let end = range?.upperBound._offset ?? _tsStrCount(s)
    var at = range?.lowerBound._offset ?? 0
    if options.contains(.regularExpression) {
        return __tsPatternRange(s, text, options, at, end)
    }
    let wanted = __tsFoldedCharacters(text, options)
    if wanted.isEmpty {
        return nil
    }
    let ignoresCase = options.contains(.caseInsensitive)
    let ignoresMarks = options.contains(.diacriticInsensitive)
    var found: Range<__StringIndex>? = nil
    while at < end {
        var i = at
        var k = 0
        while k < wanted.count && i < end {
            let c = _tsCharacterAt(s, i)
            if c != wanted[k] && !(ignoresCase && __Text_lowercased(String(c)) == String(wanted[k]))
                && !(ignoresMarks && __tsFoldedCharacters(String(c), options) == [wanted[k]])
            {
                break
            }
            i = _tsGraphemeEnd(s, i)
            k += 1
        }
        if k == wanted.count && (!options.contains(.anchored) || !options.contains(.backwards) || i == end) {
            found = __StringIndex(_offset: at)..<__StringIndex(_offset: i)
            if !options.contains(.backwards) {
                return found
            }
        }
        if options.contains(.anchored) && !options.contains(.backwards) {
            return nil
        }
        at = _tsGraphemeEnd(s, at)
    }
    return found
}
func __String_enumerateLines(_ s: String, invoking body: @escaping (String, inout Bool) -> Void) {
    var stop = false
    var line = ""
    var open = false
    for c in s {
        if c.isNewline {
            body(line, &stop)
            if stop {
                return
            }
            line = ""
            open = false
        } else {
            line.append(c)
            open = true
        }
    }
    if open {
        body(line, &stop)
    }
}
func __String_replacingOccurrences(
    _ s: String, of target: String, with replacement: String, options: __CompareOptions,
    range: Range<__StringIndex>? = nil
) -> String {
    var out = ""
    var at = range?.lowerBound._offset ?? 0
    let end = range?.upperBound._offset ?? _tsStrCount(s)
    if options.contains(.regularExpression) {
        return __tsPatternReplaced(s, target, replacement, options, at, end)
    }
    out += _tsSubstring(s, 0, at)
    while at < end,
        let r = __String_range(
        s, of: target, options: options, range: __StringIndex(_offset: at)..<__StringIndex(_offset: end))
    {
        out += _tsSubstring(s, at, r.lowerBound._offset)
        out += replacement
        at = r.upperBound._offset
    }
    return out + _tsSubstring(s, at, _tsStrCount(s))
}
func __String_compare(_ s: String, _ other: String, options: __CompareOptions = []) -> ComparisonResult {
    let a = __tsFoldedCharacters(s, options)
    let b = __tsFoldedCharacters(other, options)
    var i = 0
    var j = 0
    while i < a.count && j < b.count {
        if options.contains(.numeric), let m = a[i].wholeNumberValue, let n = b[j].wholeNumberValue {
            var (x, y) = (m, n)
            i += 1
            j += 1
            while i < a.count, let d = a[i].wholeNumberValue {
                x = x * 10 + d
                i += 1
            }
            while j < b.count, let d = b[j].wholeNumberValue {
                y = y * 10 + d
                j += 1
            }
            if x != y {
                return x < y ? .orderedAscending : .orderedDescending
            }
            continue
        }
        if a[i] != b[j] {
            return a[i] < b[j] ? .orderedAscending : .orderedDescending
        }
        i += 1
        j += 1
    }
    if a.count - i == b.count - j {
        return .orderedSame
    }
    return a.count - i < b.count - j ? .orderedAscending : .orderedDescending
}
func __String_caseInsensitiveCompare(_ s: String, _ other: String) -> ComparisonResult {
    return __String_compare(s, other, options: .caseInsensitive)
}
func __String_localizedCaseInsensitiveCompare(_ s: String, _ other: String) -> ComparisonResult {
    return __String_compare(s, other, options: .caseInsensitive)
}
// As readers sort: marks matter after letters, and case after marks, with
// small letters first.
func __tsReadersCompare(_ s: String, _ other: String, _ more: __CompareOptions) -> ComparisonResult {
    let first = __String_compare(s, other, options: [.caseInsensitive, .diacriticInsensitive, more])
    if first != .orderedSame {
        return first
    }
    let second = __String_compare(s, other, options: [.caseInsensitive, more])
    if second != .orderedSame {
        return second
    }
    return __String_compare(other, s, options: more)
}
func __String_localizedCompare(_ s: String, _ other: String) -> ComparisonResult {
    return __tsReadersCompare(s, other, [])
}
func __String_localizedStandardCompare(_ s: String, _ other: String) -> ComparisonResult {
    return __tsReadersCompare(s, other, .numeric)
}
func __String_localizedStandardRange(_ s: String, of text: String) -> Range<__StringIndex>? {
    return __String_range(s, of: text, options: [.caseInsensitive, .diacriticInsensitive])
}
func __String_get_localizedUppercase(_ s: String) -> String { return __Text_uppercased(s) }
func __String_get_localizedLowercase(_ s: String) -> String { return __Text_lowercased(s) }
func __String_get_localizedCapitalized(_ s: String) -> String { return s.capitalized }
func __String_localizedCaseInsensitiveContains(_ s: String, _ other: String) -> Bool {
    return __String_range(s, of: other, options: .caseInsensitive) != nil
}
func __String_localizedStandardContains(_ s: String, _ other: String) -> Bool {
    return __String_localizedStandardRange(s, of: other) != nil
}
func __String_padding(_ s: String, toLength length: Int, withPad pad: String, startingAt start: Int) -> String {
    let own = Array(s)
    if own.count >= length {
        return String(own[0..<length])
    }
    let more = Array(pad)
    var out = s
    var k = start
    for _ in own.count..<length {
        out.append(more[k % more.count])
        k += 1
    }
    return out
}
struct UUID: Hashable, Comparable, CustomStringConvertible, Sendable {
    let __high: UInt64
    let __low: UInt64
    init() {
        // (Version 4, of random numbers.)
        __high = __tsRandomNext() & 0xFFFF_FFFF_FFFF_0FFF | 0x4000
        __low = __tsRandomNext() & 0x3FFF_FFFF_FFFF_FFFF | 0x8000_0000_0000_0000
    }
    init?(uuidString: String) {
        var parts: [UInt64] = [0, 0]
        var digits = 0
        let all = Array(uuidString.utf8)
        if all.count != 36 {
            return nil
        }
        for i in 0..<36 {
            if i == 8 || i == 13 || i == 18 || i == 23 {
                if all[i] != 45 {
                    return nil
                }
                continue
            }
            let b = UInt64(all[i])
            let d: UInt64
            if b >= 48 && b <= 57 {
                d = b - 48
            } else if b | 32 >= 97 && b | 32 <= 102 {
                d = (b | 32) - 87
            } else {
                return nil
            }
            parts[digits / 16] = parts[digits / 16] << 4 | d
            digits += 1
        }
        __high = parts[0]
        __low = parts[1]
    }
    var uuidString: String {
        var out = ""
        for i in 0..<32 {
            if i == 8 || i == 12 || i == 16 || i == 20 {
                out += "-"
            }
            let part = i < 16 ? __high : __low
            out += String(Int(part >> UInt64(60 - i % 16 * 4) & 15), radix: 16, uppercase: true)
        }
        return out
    }
    var description: String { uuidString }
    static func < (a: UUID, b: UUID) -> Bool {
        return a.__high != b.__high ? a.__high < b.__high : a.__low < b.__low
    }
}
// Percent encoding: the scalars that are not allowed, and all outside ASCII,
// as the bytes of their UTF-8.
func __String_addingPercentEncoding(_ s: String, withAllowedCharacters allowed: CharacterSet) -> String? {
    let digits = Array("0123456789ABCDEF".utf8)
    var out: [UInt8] = []
    for b in s.utf8 {
        if b < 128 && allowed.contains(Unicode.Scalar(b)) {
            out.append(b)
        } else {
            out.append(37)
            out.append(digits[Int(b >> 4)])
            out.append(digits[Int(b & 15)])
        }
    }
    return String(decoding: out, as: UTF8.self)
}
func __String_get_removingPercentEncoding(_ s: String) -> String? {
    let all = Array(s.utf8)
    var out: [UInt8] = []
    var i = 0
    while i < all.count {
        if all[i] == 37 {
            guard i + 2 < all.count, let a = __tsHexDigit(all[i + 1]), let b = __tsHexDigit(all[i + 2]) else {
                return nil
            }
            out.append(a << 4 | b)
            i += 3
        } else {
            out.append(all[i])
            i += 1
        }
    }
    let text = String(decoding: out, as: UTF8.self)
    return Array(text.utf8) == out ? text : nil
}
func __tsHexDigit(_ b: UInt8) -> UInt8? {
    switch b {
    case 48...57:
        return b - 48
    case 65...70:
        return b - 55
    case 97...102:
        return b - 87
    default:
        return nil
    }
}
// `1,234,567` for `1234567`.
func __tsGrouped(_ digits: String) -> String {
    var out = ""
    var left = digits.count
    for c in digits {
        out.append(c)
        left -= 1
        if left > 0 && left % 3 == 0 {
            out.append(",")
        }
    }
    return out
}
func __Int_formatted(_ x: Int) -> String {
    return (x < 0 ? "-" : "") + __tsGrouped("\(x.magnitude)")
}
func __Double_formatted(_ x: Double) -> String {
    if x.isNaN {
        return "NaN"
    }
    let sign = x < 0 || (x == 0 && 1 / x < 0) ? "-" : ""
    if x.isInfinite {
        return sign + "∞"
    }
    let parts = String(format: "%.6f", abs(x)).split(separator: ".")
    var fraction = String(parts[1])
    while fraction.last == "0" {
        fraction.removeLast()
    }
    return sign + __tsGrouped(String(parts[0])) + (fraction.isEmpty ? "" : "." + fraction)
}
// `a, b, and c`
func __Array_formatted(_ xs: [String]) -> String {
    if xs.count < 3 {
        return xs.joined(separator: " and ")
    }
    return xs.dropLast().joined(separator: ", ") + ", and " + xs[xs.count - 1]
}
// What `.number`, `.percent` and `.currency(code:)` say of a number's text.
struct __NumberStyle {
    struct Precision {
        let __low: Int
        let __high: Int
        var __significant = false
        static func fractionLength(_ n: Int) -> Precision { return Precision(__low: n, __high: n) }
        static func fractionLength(_ r: ClosedRange<Int>) -> Precision {
            return Precision(__low: r.lowerBound, __high: r.upperBound)
        }
        static func fractionLength(_ r: PartialRangeThrough<Int>) -> Precision {
            return Precision(__low: 0, __high: r.upperBound)
        }
        static func significantDigits(_ n: Int) -> Precision {
            return Precision(__low: n, __high: n, __significant: true)
        }
        static func significantDigits(_ r: ClosedRange<Int>) -> Precision {
            return Precision(__low: r.lowerBound, __high: r.upperBound, __significant: true)
        }
        static func significantDigits(_ r: PartialRangeThrough<Int>) -> Precision {
            return Precision(__low: 1, __high: r.upperBound, __significant: true)
        }
    }
    struct Grouping {
        let __on: Bool
        static let automatic = Grouping(__on: true)
        static let never = Grouping(__on: false)
    }
    struct SignStrategy {
        // 0: for numbers below zero, 1: always, 2: always but for zero,
        // 3: never.
        let __kind: Int
        static let automatic = SignStrategy(__kind: 0)
        static let never = SignStrategy(__kind: 3)
        static func always(includingZero: Bool = true) -> SignStrategy {
            return SignStrategy(__kind: includingZero ? 1 : 2)
        }
    }
    struct Notation {
        let __kind: Int
        static let automatic = Notation(__kind: 0)
        static let compactName = Notation(__kind: 1)
        static let scientific = Notation(__kind: 2)
    }
    var __before = ""
    var __after = ""
    var __times = 1.0
    var __precision: Precision? = nil
    var __groups = true
    var __sign = 0
    var __notation = 0
    static var number: __NumberStyle { return __NumberStyle() }
    static var percent: __NumberStyle { return __NumberStyle(__after: "%", __times: 100) }
    static func currency(code: String) -> __NumberStyle {
        let signs = ["USD": "$", "EUR": "€", "GBP": "£", "JPY": "¥", "INR": "₹"]
        let digits = code == "JPY" ? 0 : 2
        return __NumberStyle(
            __before: signs[code] ?? code + "\u{a0}", __precision: Precision(__low: digits, __high: digits))
    }
    func precision(_ p: Precision) -> __NumberStyle {
        var s = self
        s.__precision = p
        return s
    }
    func grouping(_ g: Grouping) -> __NumberStyle {
        var s = self
        s.__groups = g.__on
        return s
    }
    func sign(strategy: SignStrategy) -> __NumberStyle {
        var s = self
        s.__sign = strategy.__kind
        return s
    }
    func notation(_ n: Notation) -> __NumberStyle {
        var s = self
        s.__notation = n.__kind
        return s
    }
    func scale(_ by: Double) -> __NumberStyle {
        var s = self
        s.__times = __times * by
        return s
    }
    // `digits.fraction`, where zeros at the end are more than wanted.
    func __text(_ negative: Bool, _ digits: String, _ fraction: String, _ low: Int, _ end: String = "") -> String {
        var f = fraction
        while f.count > low && f.last == "0" {
            f.removeLast()
        }
        let zero = digits.allSatisfy { $0 == "0" } && f.allSatisfy { $0 == "0" }
        let plus = !negative && (__sign == 1 || (__sign == 2 && !zero))
        let sign = negative && __sign != 3 ? "-" : plus ? "+" : ""
        return sign + __before + (__groups ? __tsGrouped(digits) : digits) + (f.isEmpty ? "" : "." + f) + end + __after
    }
    // With `high` digits that matter, and at least `low`.
    func __significant(_ negative: Bool, _ x: Double, _ low: Int, _ high: Int, _ end: String = "") -> String {
        let parts = String(format: "%.\(max(high - 1, 0))e", x).split(separator: "e")
        let digits = parts[0].filter { $0 != "." }
        let point = Int(parts[1])! + 1
        if point <= 0 {
            return __text(negative, "0", String(repeating: "0", count: -point) + digits, low - point, end)
        }
        if point >= digits.count {
            return __text(negative, digits + String(repeating: "0", count: point - digits.count), "", 0, end)
        }
        return __text(negative, String(digits.prefix(point)), String(digits.dropFirst(point)), max(low - point, 0), end)
    }
    func __format(_ negative: Bool, _ value: Double) -> String {
        var x = value * __times
        if __notation == 2 {
            let p = __precision ?? Precision(__low: 0, __high: 6)
            let parts = String(format: "%.\(max(p.__significant ? p.__high - 1 : p.__high, 0))e", x).split(separator: "e")
            let number = parts[0].split(separator: ".")
            return __text(
                negative, String(number[0]), number.count > 1 ? String(number[1]) : "",
                p.__significant ? p.__low - 1 : p.__low, "E\(Int(parts[1])!)")
        }
        if __notation == 1 {
            var end = ""
            // (Rounding can make a thousand of 999,950.)
            for name in ["K", "M", "B", "T"] where x >= 999.5 {
                x /= 1000
                end = name
            }
            guard let p = __precision else {
                return x >= 99.5
                    ? __text(negative, String(format: "%.0f", x), "", 0, end) : __significant(negative, x, 1, 2, end)
            }
            return p.__significant ? __significant(negative, x, p.__low, p.__high, end) : __fixed(negative, x, p, end)
        }
        if let p = __precision, p.__significant {
            return __significant(negative, x, p.__low, p.__high)
        }
        return __fixed(negative, x, __precision ?? Precision(__low: 0, __high: 6), "")
    }
    func __fixed(_ negative: Bool, _ x: Double, _ p: Precision, _ end: String) -> String {
        let parts = String(format: "%.\(p.__high)f", x).split(separator: ".")
        return __text(negative, String(parts[0]), parts.count > 1 ? String(parts[1]) : "", p.__low, end)
    }
}
func __Int_formatted(_ x: Int, _ style: __NumberStyle) -> String {
    let p = style.__precision
    var style = style
    if style.__after == "%" {
        // (25 is 25%.)
        style.__times = style.__times / 100
    }
    if style.__notation != 0 || style.__times != 1 || (p != nil && p!.__significant) {
        return style.__format(x < 0, Double(x.magnitude))
    }
    let low = p == nil ? 0 : p!.__low
    return style.__text(x < 0, "\(x.magnitude)", String(repeating: "0", count: low), low)
}
func __Double_formatted(_ x: Double, _ style: __NumberStyle) -> String {
    if x.isNaN || x.isInfinite {
        return x.formatted()
    }
    return style.__format(x < 0 || (x == 0 && 1 / x < 0), abs(x))
}
