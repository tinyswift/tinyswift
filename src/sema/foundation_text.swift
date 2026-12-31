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
