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
}
func __tsFoldedCharacters(_ s: String, _ options: __CompareOptions) -> [Character] {
    return Array(options.contains(.caseInsensitive) ? __Text_lowercased(s) : s)
}
func __String_range(
    _ s: String, of text: String, options: __CompareOptions = [], range: Range<__StringIndex>? = nil
) -> Range<__StringIndex>? {
    let wanted = __tsFoldedCharacters(text, options)
    if wanted.isEmpty {
        return nil
    }
    let ignoresCase = options.contains(.caseInsensitive)
    let end = range?.upperBound._offset ?? _tsStrCount(s)
    var at = range?.lowerBound._offset ?? 0
    var found: Range<__StringIndex>? = nil
    while at < end {
        var i = at
        var k = 0
        while k < wanted.count && i < end {
            let c = _tsCharacterAt(s, i)
            if c != wanted[k] && !(ignoresCase && __Text_lowercased(String(c)) == String(wanted[k])) {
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
func __String_replacingOccurrences(
    _ s: String, of target: String, with replacement: String, options: __CompareOptions,
    range: Range<__StringIndex>? = nil
) -> String {
    var out = ""
    var at = range?.lowerBound._offset ?? 0
    let end = range?.upperBound._offset ?? _tsStrCount(s)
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
func __String_localizedCaseInsensitiveContains(_ s: String, _ other: String) -> Bool {
    return __String_range(s, of: other, options: .caseInsensitive) != nil
}
func __String_localizedStandardContains(_ s: String, _ other: String) -> Bool {
    return __String_range(s, of: other, options: .caseInsensitive) != nil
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
